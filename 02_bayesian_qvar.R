# ============================================================================
# 文件: 02_bayesian_qvar.R
# 功能: 贝叶斯核范数分位数VAR的完整实现
# ============================================================================

# 依赖检查与安装
check_and_install_packages <- function() {
  required_packages <- c(
    "MASS", "mvtnorm", "GIGrvg", "Matrix", "coda",
    "foreach", "doParallel", "progress", "Rcpp",
    "RcppArmadillo", "ggplot2", "reshape2", "plotly",
    "gridExtra", "viridis", "bayesplot", "qgraph",
    "igraph", "network", "sna", "tidyverse"
  )
  
  for (pkg in required_packages) {
    if (!require(pkg, character.only = TRUE)) {
      cat(sprintf("安装包: %s\n", pkg))
      install.packages(pkg, dependencies = TRUE)
      library(pkg, character.only = TRUE)
    }
  }
}

# 检查并安装依赖
check_and_install_packages()

# 加载Rcpp函数（如果存在）
if (file.exists("src/gibbs_helpers.cpp")) {
  Rcpp::sourceCpp("src/gibbs_helpers.cpp")
}

# ============================================================================
# 主函数: Bayesian核范数分位数VAR
# ============================================================================

bayesian_nuclear_norm_qvar <- function(
    Y, tau = 0.95, p = 1, n_mcmc = 5000, n_burn = 1000,
    n_chains = 3, kappa_prior = c(1, 0.1),
    sigma2_prior = c(0.001, 0.001), r_max = NULL,
    parallel = FALSE, verbose = TRUE, seed = 123
) {
  
  # 参数验证
  validate_inputs(Y, tau, p, n_mcmc, n_burn, n_chains)
  
  # 设置随机种子
  set.seed(seed)
  
  # 数据准备
  T_orig <- nrow(Y)
  N <- ncol(Y)
  T_eff <- T_orig - p
  
  if (T_eff <= 0) {
    stop(sprintf("样本量不足: T=%d, p=%d", T_orig, p))
  }
  
  # 数据矩阵
  Y_t <- Y[(p+1):T_orig, , drop = FALSE]
  
  # 构建设计矩阵X
  X <- construct_design_matrix(Y, p)
  K <- ncol(X)
  
  # 确定最大因子数
  if (is.null(r_max)) {
    r_max <- determine_max_rank(T_eff, N)
  }
  
  # 并行运行多链
  if (n_chains > 1 && parallel) {
    results <- run_parallel_chains(
      Y_t, X, tau, p, n_mcmc, n_burn,
      kappa_prior, sigma2_prior, r_max,
      n_chains, verbose
    )
  } else {
    # 单链运行
    results <- list(
      run_single_chain(
        Y_t, X, tau, p, n_mcmc, n_burn,
        kappa_prior, sigma2_prior, r_max,
        chain_id = 1, verbose, seed
      )
    )
  }
  
  # 后处理
  processed_results <- process_mcmc_results(results, n_chains > 1)
  
  # 返回完整结果
  return(structure(
    list(
      posterior_samples = processed_results$samples,
      posterior_summary = processed_results$summary,
      convergence_diagnostics = processed_results$diagnostics,
      model_info = list(
        tau = tau,
        p = p,
        N = N,
        T_eff = T_eff,
        K = K,
        r_max = r_max,
        n_mcmc = n_mcmc,
        n_burn = n_burn,
        n_chains = ifelse(n_chains > 1, n_chains, 1),
        settings = list(
          kappa_prior = kappa_prior,
          sigma2_prior = sigma2_prior,
          parallel = parallel
        )
      ),
      data = list(
        Y_t = Y_t,
        X = X,
        original_Y = Y,
        dates = if (!is.null(rownames(Y))) rownames(Y)[(p+1):T_orig] else NULL
      )
    ),
    class = "bqvar_result"
  ))
}

# ============================================================================
# 验证函数
# ============================================================================

validate_inputs <- function(Y, tau, p, n_mcmc, n_burn, n_chains) {
  if (!is.matrix(Y)) stop("Y必须是数值矩阵")
  if (any(is.na(Y))) stop("Y不能包含缺失值")
  if (tau <= 0 || tau >= 1) stop("tau必须在(0,1)之间")
  if (p < 0) stop("p必须是非负整数")
  if (n_mcmc <= n_burn) stop("n_mcmc必须大于n_burn")
  if (n_chains < 1) stop("n_chains必须至少为1")
  if (nrow(Y) < 2*p + 10) {
    warning("样本量可能不足，建议减少p或增加数据")
  }
}

construct_design_matrix <- function(Y, p) {
  T_orig <- nrow(Y)
  T_eff <- T_orig - p
  N <- ncol(Y)
  
  # 从截距开始
  X <- matrix(1, T_eff, 1)
  
  # 添加滞后项
  for (lag in 1:p) {
    lag_matrix <- Y[(p+1-lag):(T_orig-lag), , drop = FALSE]
    X <- cbind(X, lag_matrix)
  }
  
  # 添加列名以便调试
  colnames(X) <- c(
    "Intercept",
    paste0("Lag", rep(1:p, each = N), "_", rep(1:N, times = p))
  )
  
  return(X)
}

determine_max_rank <- function(T_eff, N) {
  # 基于信息准则确定最大潜在秩
  max_possible <- min(T_eff, N)
  suggested <- min(10, floor(max_possible / 2))
  
  # 确保至少为2
  return(max(2, suggested))
}

# ============================================================================
# 并行链运行
# ============================================================================

run_parallel_chains <- function(
    Y_t, X, tau, p, n_mcmc, n_burn,
    kappa_prior, sigma2_prior, r_max,
    n_chains, verbose
) {
  
  cl <- parallel::makeCluster(
    min(n_chains, parallel::detectCores() - 1),
    type = "PSOCK"
  )
  
  doParallel::registerDoParallel(cl)
  
  # 导出必要函数到集群
  parallel::clusterExport(cl, c(
    "run_single_chain", "update_ald_latent",
    "update_regression_coefficients", "update_factor_structure",
    "update_variance_parameter", "update_kappa_parameter",
    "apply_identification", "compute_log_likelihood"
  ), envir = environment())
  
  # 加载必要包到集群
  parallel::clusterEvalQ(cl, {
    library(MASS)
    library(mvtnorm)
    library(GIGrvg)
    library(Matrix)
  })
  
  chain_results <- foreach::foreach(
    chain = 1:n_chains,
    .packages = c("MASS", "mvtnorm", "GIGrvg", "Matrix"),
    .combine = list,
    .multicombine = TRUE
  ) %dopar% {
    # 每个链使用不同的随机种子
    set.seed(chain * 1000 + as.integer(Sys.time()))
    
    run_single_chain(
      Y_t = Y_t,
      X = X,
      tau = tau,
      p = p,
      n_mcmc = n_mcmc,
      n_burn = n_burn,
      kappa_prior = kappa_prior,
      sigma2_prior = sigma2_prior,
      r_max = r_max,
      chain_id = chain,
      verbose = verbose && chain == 1
    )
  }
  
  parallel::stopCluster(cl)
  
  return(chain_results)
}

# ============================================================================
# 单链MCMC实现
# ============================================================================

run_single_chain <- function(
    Y_t, X, tau, p, n_mcmc, n_burn,
    kappa_prior, sigma2_prior, r_max,
    chain_id = 1, verbose = TRUE, seed = NULL
) {
  
  if (!is.null(seed)) set.seed(seed)
  
  T_eff <- nrow(Y_t)
  N <- ncol(Y_t)
  K <- ncol(X)
  
  # 初始化参数
  init <- initialize_parameters(T_eff, N, K, r_max, tau)
  
  # 存储容器
  storage <- create_storage_containers(n_mcmc, n_burn, T_eff, N, K, r_max)
  
  # 进度条
  if (verbose) {
    pb <- progress::progress_bar$new(
      format = sprintf("链 %d [:bar] :percent 时间: :eta", chain_id),
      total = n_mcmc,
      width = 80
    )
  }
  
  # MCMC主循环
  for (iter in 1:n_mcmc) {
    
    # 1. 计算当前残差
    Z <- init$F %*% t(init$Lambda)
    residuals <- Y_t - X %*% t(init$B) - Z
    
    # 2. 更新ALD潜变量
    init$W <- update_ald_latent(
      residuals = residuals,
      theta = init$theta,
      psi = init$psi,
      sigma2 = init$sigma2
    )
    
    # 3. 更新回归系数
    init$B <- update_regression_coefficients(
      Y_t = Y_t,
      X = X,
      Z = Z,
      W = init$W,
      theta = init$theta,
      psi = init$psi,
      sigma2 = init$sigma2,
      B_current = init$B
    )
    
    # 4. 更新因子结构
    factor_update <- update_factor_structure(
      Y_t = Y_t,
      X = X,
      B = init$B,
      W = init$W,
      theta = init$theta,
      psi = init$psi,
      sigma2 = init$sigma2,
      kappa = init$kappa,
      F_current = init$F,
      Lambda_current = init$Lambda,
      r_max = r_max,
      iter = iter
    )
    
    init$F <- factor_update$F
    init$Lambda <- factor_update$Lambda
    
    # 5. 更新方差参数
    init$sigma2 <- update_variance_parameter(
      residuals = Y_t - X %*% t(init$B) - (init$F %*% t(init$Lambda)),
      W = init$W,
      theta = init$theta,
      psi = init$psi,
      sigma2_prior = sigma2_prior
    )
    
    # 6. 更新核范数参数
    init$kappa <- update_kappa_parameter(
      F_mat = init$F,
      Lambda = init$Lambda,
      kappa_prior = kappa_prior,
      r_max = r_max
    )
    
    # 7. 计算对数似然
    current_loglik <- compute_log_likelihood(
      Y_t = Y_t,
      X = X,
      B = init$B,
      Z = init$F %*% t(init$Lambda),
      W = init$W,
      theta = init$theta,
      psi = init$psi,
      sigma2 = init$sigma2
    )
    
    # 保存样本（跳过预烧期）
    if (iter > n_burn) {
      idx <- iter - n_burn
      save_current_state(
        storage = storage,
        idx = idx,
        B = init$B,
        F_mat = init$F,
        Lambda = init$Lambda,
        sigma2 = init$sigma2,
        kappa = init$kappa,
        effective_rank = factor_update$effective_rank,
        log_lik = current_loglik
      )
    }
    
    # 更新进度条
    if (verbose && iter %% 100 == 0) {
      pb$update(iter / n_mcmc)
    }
  }
  
  # 返回链结果
  return(list(
    chain_id = chain_id,
    samples = storage,
    final_state = init,
    settings = list(
      tau = tau,
      p = p,
      n_mcmc = n_mcmc,
      n_burn = n_burn,
      r_max = r_max
    )
  ))
}

# ============================================================================
# 初始化函数
# ============================================================================

initialize_parameters <- function(T_eff, N, K, r_max, tau) {
  list(
    # 回归系数
    B = matrix(rnorm(N * K, sd = 0.1), N, K),
    
    # 因子结构
    F = matrix(rnorm(T_eff * r_max, sd = 0.1), T_eff, r_max),
    Lambda = matrix(rnorm(N * r_max, sd = 0.1), N, r_max),
    
    # ALD参数
    theta = (1 - 2*tau) / (tau * (1 - tau)),
    psi = 2 / (tau * (1 - tau)),
    sigma2 = 1.0,
    W = matrix(1, T_eff, N),
    
    # 核范数参数
    kappa = 1.0
  )
}

create_storage_containers <- function(n_mcmc, n_burn, T_eff, N, K, r_max) {
  n_post <- n_mcmc - n_burn
  
  return(list(
    B_samples = array(0, dim = c(n_post, N, K)),
    F_samples = array(0, dim = c(n_post, T_eff, r_max)),
    Lambda_samples = array(0, dim = c(n_post, N, r_max)),
    sigma2_samples = numeric(n_post),
    kappa_samples = numeric(n_post),
    effective_rank_samples = integer(n_post),
    log_likelihood_samples = numeric(n_post)
  ))
}

# ============================================================================
# 核心更新函数（学术严谨实现）
# ============================================================================

# 更新ALD潜变量
update_ald_latent <- function(residuals, theta, psi, sigma2) {
  T_eff <- nrow(residuals)
  N <- ncol(residuals)
  
  W_new <- matrix(0, T_eff, N)
  
  for (i in 1:N) {
    for (t in 1:T_eff) {
      epsilon <- residuals[t, i]
      
      # GIG分布参数 (Kozumi & Kobayashi, 2011, Eq. 6)
      chi <- epsilon^2 / (sigma2 * psi)
      psi_gig <- 2/sigma2 + theta^2/psi
      
      # 数值稳定性
      chi <- max(chi, 1e-10)
      psi_gig <- max(psi_gig, 1e-10)
      
      # 从GIG(0.5, chi, psi_gig)抽样
      W_new[t, i] <- GIGrvg::rgig(
        n = 1,
        lambda = 0.5,
        chi = chi,
        psi = psi_gig
      )
    }
  }
  
  return(W_new)
}

# 更新回归系数
update_regression_coefficients <- function(
    Y_t, X, Z, W, theta, psi, sigma2, B_current
) {
  T_eff <- nrow(Y_t)
  N <- ncol(Y_t)
  K <- ncol(X)
  
  B_new <- B_current
  
  for (i in 1:N) {
    # 调整的响应变量
    y_star <- Y_t[, i] - Z[, i] - theta * W[, i]
    
    # 对角权重矩阵
    V_inv <- diag(1 / (psi * sigma2 * W[, i] + 1e-8))
    
    # 精度矩阵（添加ridge正则化）
    XtVX <- t(X) %*% V_inv %*% X
    ridge <- diag(1e-6, K)
    
    # 检查条件数
    if (rcond(XtVX) < 1e-12) {
      XtVX <- XtVX + ridge
    }
    
    # 计算后验均值和协方差
    Prec <- XtVX + ridge
    Cov <- solve(Prec)
    Mean <- Cov %*% (t(X) %*% V_inv %*% y_star)
    
    # 从多元正态后验抽样
    B_new[i, ] <- MASS::mvrnorm(
      n = 1,
      mu = Mean,
      Sigma = Cov
    )
  }
  
  return(B_new)
}

# 更新因子结构（Ando 2024核心）
update_factor_structure <- function(
    Y_t, X, B, W, theta, psi, sigma2, kappa,
    F_current, Lambda_current, r_max, iter
) {
  T_eff <- nrow(Y_t)
  N <- ncol(Y_t)
  
  # 计算回归残差
  E <- Y_t - X %*% t(B)
  
  # 更新Lambda（因子载荷）
  Lambda_new <- update_factor_loadings(
    E = E, F_mat = F_current, W = W,
    theta = theta, psi = psi, sigma2 = sigma2,
    kappa = kappa, r_max = r_max
  )
  
  # 更新F（共同因子）
  F_new <- update_common_factors(
    E = E, Lambda = Lambda_new, W = W,
    theta = theta, psi = psi, sigma2 = sigma2,
    kappa = kappa, r_max = r_max
  )
  
  # 应用识别条件（每10次迭代）
  if (iter %% 10 == 0) {
    identified <- apply_identification(F_new, Lambda_new, r_max)
    F_new <- identified$F
    Lambda_new <- identified$Lambda
  }
  
  # 计算有效秩
  Z_temp <- F_new %*% t(Lambda_new)
  svd_result <- svd(Z_temp)
  effective_rank <- sum(svd_result$d > 1/sqrt(max(T_eff, N)))
  
  return(list(
    F = F_new,
    Lambda = Lambda_new,
    effective_rank = effective_rank,
    singular_values = svd_result$d
  ))
}

# 更新因子载荷
update_factor_loadings <- function(E, F_mat, W, theta, psi, sigma2, kappa, r_max) {
  N <- ncol(E)
  Lambda_new <- matrix(0, N, r_max)
  
  for (i in 1:N) {
    # 调整的响应变量
    y_star <- E[, i] - theta * W[, i]
    
    # 权重矩阵
    V_inv <- diag(1 / (psi * sigma2 * W[, i] + 1e-8))
    
    # 精度矩阵（包含核范数先验）
    FtVinvF <- t(F_mat) %*% V_inv %*% F_mat
    kappa_prior <- kappa * diag(r_max)
    
    Prec <- FtVinvF + kappa_prior
    
    # 数值稳定性
    if (rcond(Prec) < 1e-12) {
      Prec <- Prec + diag(1e-6, r_max)
    }
    
    # 后验参数
    Cov <- solve(Prec)
    Mean <- Cov %*% (t(F_mat) %*% V_inv %*% y_star)
    
    # 抽样
    Lambda_new[i, ] <- MASS::mvrnorm(1, mu = Mean, Sigma = Cov)
  }
  
  return(Lambda_new)
}

# 更新共同因子
update_common_factors <- function(E, Lambda, W, theta, psi, sigma2, kappa, r_max) {
  T_eff <- nrow(E)
  F_new <- matrix(0, T_eff, r_max)
  
  for (t in 1:T_eff) {
    # 调整的响应变量
    y_star <- E[t, ] - theta * W[t, ]
    
    # 权重矩阵
    V_inv <- diag(1 / (psi * sigma2 * W[t, ] + 1e-8))
    
    # 精度矩阵
    LtVinvL <- t(Lambda) %*% V_inv %*% Lambda
    kappa_prior <- kappa * diag(r_max)
    
    Prec <- LtVinvL + kappa_prior
    
    if (rcond(Prec) < 1e-12) {
      Prec <- Prec + diag(1e-6, r_max)
    }
    
    # 后验参数
    Cov <- solve(Prec)
    Mean <- Cov %*% (t(Lambda) %*% V_inv %*% y_star)
    
    # 抽样
    F_new[t, ] <- MASS::mvrnorm(1, mu = Mean, Sigma = Cov)
  }
  
  return(F_new)
}

# 应用识别条件（Ando 2024, Remark 2）
apply_identification <- function(F_mat, Lambda, r_max) {
  T_eff <- nrow(F_mat)
  N <- ncol(Lambda)
  
  # 计算交互效应矩阵
  Z <- F_mat %*% t(Lambda)
  
  # SVD分解
  svd_result <- svd(Z)
  
  # 确定有效秩（基于奇异值）
  singular_values <- svd_result$d
  threshold <- 1 / sqrt(max(T_eff, N))
  effective_indices <- which(singular_values > threshold)
  r_effective <- length(effective_indices)
  
  if (r_effective > 0) {
    # 提取主要成分
    U <- svd_result$u[, effective_indices, drop = FALSE]
    V <- svd_result$v[, effective_indices, drop = FALSE]
    D <- diag(sqrt(singular_values[effective_indices]), r_effective)
    
    # 旋转到识别形式
    # (1/T) F'F = I_r, (1/N) Λ'Λ = D (对角)
    F_rotated <- U %*% D
    Lambda_rotated <- V %*% D
    
    # 标准化
    F_rotated <- scale(F_rotated, center = TRUE, scale = FALSE)
    Lambda_rotated <- scale(Lambda_rotated, center = TRUE, scale = FALSE)
    
    # 使F正交
    F_qr <- qr(F_rotated)
    F_identified <- qr.Q(F_qr) * sqrt(T_eff)
    R <- qr.R(F_qr) / sqrt(T_eff)
    Lambda_identified <- Lambda_rotated %*% solve(R)
    
    # 调整维度以匹配原始大小
    if (r_effective < r_max) {
      F_final <- cbind(F_identified, matrix(0, T_eff, r_max - r_effective))
      Lambda_final <- cbind(Lambda_identified, matrix(0, N, r_max - r_effective))
    } else {
      F_final <- F_identified
      Lambda_final <- Lambda_identified
    }
  } else {
    # 没有有效因子
    F_final <- matrix(0, T_eff, r_max)
    Lambda_final <- matrix(0, N, r_max)
  }
  
  return(list(
    F = F_final,
    Lambda = Lambda_final,
    effective_rank = r_effective,
    singular_values = singular_values
  ))
}

# 更新方差参数
update_variance_parameter <- function(residuals, W, theta, psi, sigma2_prior) {
  T_eff <- nrow(residuals)
  N <- ncol(residuals)
  
  # Inverse-Gamma先验参数
  a0 <- sigma2_prior[1]
  b0 <- sigma2_prior[2]
  
  # 计算充分统计量
  epsilon_sq_sum <- sum(residuals^2)
  w_sum <- sum(W)
  
  # 后验参数
  a_post <- a0 + (T_eff * N) / 2
  b_post <- b0 + 0.5 * (epsilon_sq_sum/psi + w_sum * (2 + theta^2/psi))
  
  # 从Inverse-Gamma抽样
  sigma2_new <- 1 / rgamma(1, shape = a_post, rate = b_post)
  
  return(sigma2_new)
}

# 更新核范数参数
update_kappa_parameter <- function(F_mat, Lambda, kappa_prior, r_max) {
  # Gamma先验参数
  a0 <- kappa_prior[1]
  b0 <- kappa_prior[2]
  
  # 计算充分统计量
  F_norm_sq <- sum(F_mat^2)
  Lambda_norm_sq <- sum(Lambda^2)
  
  # 后验参数
  T_eff <- nrow(F_mat)
  N <- ncol(Lambda)
  
  a_post <- a0 + (T_eff * r_max + N * r_max) / 2
  b_post <- b0 + 0.5 * (F_norm_sq + Lambda_norm_sq)
  
  # 从Gamma抽样
  kappa_new <- rgamma(1, shape = a_post, rate = b_post)
  
  return(kappa_new)
}

# 计算对数似然
compute_log_likelihood <- function(Y_t, X, B, Z, W, theta, psi, sigma2) {
  T_eff <- nrow(Y_t)
  N <- ncol(Y_t)
  
  # 残差
  residuals <- Y_t - X %*% t(B) - Z
  
  log_lik <- 0
  
  for (i in 1:N) {
    for (t in 1:T_eff) {
      epsilon <- residuals[t, i]
      w <- W[t, i]
      
      # 条件正态的对数似然
      log_lik <- log_lik + 
        dnorm(epsilon,
              mean = theta * w,
              sd = sqrt(psi * sigma2 * w),
              log = TRUE)
      
      # 混合权重的对数似然（逆Gamma）
      log_lik <- log_lik +
        dgamma(1/w, shape = 0.5, rate = 0.5, log = TRUE) -
        2 * log(w)  # Jacobian调整
    }
  }
  
  return(log_lik)
}

# 保存当前状态
save_current_state <- function(
    storage, idx, B, F_mat, Lambda, sigma2,
    kappa, effective_rank, log_lik
) {
  storage$B_samples[idx, , ] <- B
  storage$F_samples[idx, , ] <- F_mat
  storage$Lambda_samples[idx, , ] <- Lambda
  storage$sigma2_samples[idx] <- sigma2
  storage$kappa_samples[idx] <- kappa
  storage$effective_rank_samples[idx] <- effective_rank
  storage$log_likelihood_samples[idx] <- log_lik
}

# ============================================================================
# 后处理函数
# ============================================================================

process_mcmc_results <- function(chain_results, is_multi_chain) {
  
  if (is_multi_chain) {
    # 多链：组合并计算收敛诊断
    processed <- combine_multiple_chains(chain_results)
  } else {
    # 单链：直接处理
    processed <- process_single_chain(chain_results[[1]])
  }
  
  # 计算后验汇总统计
  posterior_summary <- compute_posterior_summary(processed$combined_samples)
  
  # 计算收敛诊断
  convergence_diagnostics <- if (is_multi_chain) {
    compute_convergence_diagnostics(chain_results)
  } else {
    compute_single_chain_diagnostics(processed$combined_samples)
  }
  
  return(list(
    samples = processed$combined_samples,
    summary = posterior_summary,
    diagnostics = convergence_diagnostics
  ))
}

combine_multiple_chains <- function(chain_results) {
  n_chains <- length(chain_results)
  
  # 提取样本维度
  sample_dims <- dim(chain_results[[1]]$samples$B_samples)
  n_post <- sample_dims[1]
  N <- sample_dims[2]
  K <- sample_dims[3]
  
  # 初始化组合存储
  combined <- list(
    B_samples = array(0, dim = c(n_post * n_chains, N, K)),
    F_samples = array(0, dim = c(n_post * n_chains, 
                                 dim(chain_results[[1]]$samples$F_samples)[2:3])),
    Lambda_samples = array(0, dim = c(n_post * n_chains,
                                      dim(chain_results[[1]]$samples$Lambda_samples)[2:3])),
    sigma2_samples = numeric(n_post * n_chains),
    kappa_samples = numeric(n_post * n_chains),
    effective_rank_samples = integer(n_post * n_chains),
    log_likelihood_samples = numeric(n_post * n_chains),
    chain_ids = rep(1:n_chains, each = n_post)
  )
  
  # 组合样本
  for (chain in 1:n_chains) {
    idx_range <- ((chain-1)*n_post + 1):(chain*n_post)
    
    combined$B_samples[idx_range, , ] <- chain_results[[chain]]$samples$B_samples
    combined$F_samples[idx_range, , ] <- chain_results[[chain]]$samples$F_samples
    combined$Lambda_samples[idx_range, , ] <- chain_results[[chain]]$samples$Lambda_samples
    combined$sigma2_samples[idx_range] <- chain_results[[chain]]$samples$sigma2_samples
    combined$kappa_samples[idx_range] <- chain_results[[chain]]$samples$kappa_samples
    combined$effective_rank_samples[idx_range] <- chain_results[[chain]]$samples$effective_rank_samples
    combined$log_likelihood_samples[idx_range] <- chain_results[[chain]]$samples$log_likelihood_samples
  }
  
  return(list(combined_samples = combined))
}

process_single_chain <- function(chain_result) {
  return(list(combined_samples = chain_result$samples))
}

compute_posterior_summary <- function(samples) {
  summary_list <- list()
  
  # 对每个参数计算后验统计量
  param_names <- c("B", "sigma2", "kappa", "effective_rank", "log_likelihood")
  
  for (param in param_names) {
    if (param == "B") {
      # 处理三维数组
      B_post <- samples$B_samples
      summary_list$B <- list(
        mean = apply(B_post, c(2, 3), mean),
        sd = apply(B_post, c(2, 3), sd),
        q025 = apply(B_post, c(2, 3), quantile, 0.025),
        q975 = apply(B_post, c(2, 3), quantile, 0.975),
        ess = apply(B_post, c(2, 3), function(x) coda::effectiveSize(coda::mcmc(x)))
      )
    } else {
      # 处理一维向量
      param_samples <- samples[[paste0(param, "_samples")]]
      summary_list[[param]] <- compute_univariate_summary(param_samples)
    }
  }
  
  # 计算因子结构的汇总
  summary_list$factor_structure <- summarize_factor_structure(samples)
  
  return(summary_list)
}

compute_univariate_summary <- function(samples) {
  list(
    mean = mean(samples),
    sd = sd(samples),
    q025 = quantile(samples, 0.025),
    q500 = quantile(samples, 0.5),
    q975 = quantile(samples, 0.975),
    ess = coda::effectiveSize(coda::mcmc(samples)),
    autocorr = coda::autocorr(coda::mcmc(samples), lags = c(1, 5, 10, 20))
  )
}

summarize_factor_structure <- function(samples) {
  # 提取因子和载荷的后验均值
  F_mean <- apply(samples$F_samples, c(2, 3), mean)
  Lambda_mean <- apply(samples$Lambda_samples, c(2, 3), mean)
  
  # 计算交互效应
  Z_mean <- F_mean %*% t(Lambda_mean)
  
  # SVD分析
  svd_result <- svd(Z_mean)
  
  # 计算解释方差比例
  singular_values <- svd_result$d
  variance_explained <- singular_values^2 / sum(singular_values^2)
  cum_variance_explained <- cumsum(variance_explained)
  
  # 确定有效因子数
  effective_rank <- sum(singular_values > (1/sqrt(nrow(Z_mean))))
  
  return(list(
    Z_mean = Z_mean,
    singular_values = singular_values,
    variance_explained = variance_explained,
    cum_variance_explained = cum_variance_explained,
    effective_rank = effective_rank,
    left_singular_vectors = svd_result$u,
    right_singular_vectors = svd_result$v
  ))
}

compute_convergence_diagnostics <- function(chain_results) {
  n_chains <- length(chain_results)
  
  diagnostics <- list()
  
  # 对每个参数计算Gelman-Rubin诊断
  param_list <- list(
    sigma2 = lapply(chain_results, function(x) x$samples$sigma2_samples),
    kappa = lapply(chain_results, function(x) x$samples$kappa_samples),
    log_lik = lapply(chain_results, function(x) x$samples$log_likelihood_samples)
  )
  
  for (param_name in names(param_list)) {
    param_chains <- param_list[[param_name]]
    
    # 转换为mcmc.list
    mcmc_list <- coda::mcmc.list(
      lapply(param_chains, coda::mcmc)
    )
    
    # 计算Gelman-Rubin统计量
    gelman_result <- tryCatch({
      coda::gelman.diag(mcmc_list, multivariate = FALSE)
    }, error = function(e) {
      list(psrf = matrix(NA, nrow = 1, ncol = 2))
    })
    
    # 计算ESS
    ess <- coda::effectiveSize(mcmc_list)
    
    diagnostics[[param_name]] <- list(
      gelman_rubin = gelman_result,
      effective_sample_size = ess,
      rhat = if (!all(is.na(gelman_result$psrf))) max(gelman_result$psrf[, 1]) else NA,
      converged = if (!is.na(gelman_result$psrf[1, 1])) 
        all(gelman_result$psrf[, 1] < 1.1) else FALSE
    )
  }
  
  # 总体收敛评估
  diagnostics$overall_convergence <- all(
    sapply(diagnostics, function(x) x$converged),
    na.rm = TRUE
  )
  
  return(diagnostics)
}

compute_single_chain_diagnostics <- function(samples) {
  list(
    effective_sample_size = list(
      sigma2 = coda::effectiveSize(coda::mcmc(samples$sigma2_samples)),
      kappa = coda::effectiveSize(coda::mcmc(samples$kappa_samples)),
      log_lik = coda::effectiveSize(coda::mcmc(samples$log_likelihood_samples))
    ),
    autocorrelation = list(
      sigma2 = coda::autocorr(coda::mcmc(samples$sigma2_samples), lags = c(1, 5, 10, 20)),
      kappa = coda::autocorr(coda::mcmc(samples$kappa_samples), lags = c(1, 5, 10, 20)),
      log_lik = coda::autocorr(coda::mcmc(samples$log_likelihood_samples), lags = c(1, 5, 10, 20))
    ),
    geweke_diagnostic = list(
      sigma2 = coda::geweke.diag(coda::mcmc(samples$sigma2_samples)),
      kappa = coda::geweke.diag(coda::mcmc(samples$kappa_samples)),
      log_lik = coda::geweke.diag(coda::mcmc(samples$log_likelihood_samples))
    )
  )
}