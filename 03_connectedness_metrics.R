# ============================================================================
# 文件: 03_connectedness_metrics.R
# 功能: Ando (2024) 场景依赖连通性度量计算
# ============================================================================

# 加载必要包
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  Matrix, abind, purrr, furrr, future
)

# ============================================================================
# 主函数：计算场景依赖的连通性度量
# ============================================================================

calculate_scenario_connectedness <- function(
    model_result,
    shock_type = "combined",  # "idiosyncratic", "common", "combined"
    H = 12,
    scenario_type = "fixed",  # "fixed", "custom", "historical"
    scenario_path = NULL,
    normalization = TRUE,
    generalized = TRUE,
    parallel = FALSE
) {
  
  # 输入验证
  validate_connectivity_inputs(model_result, shock_type, H, scenario_type)
  
  # 提取模型参数
  params <- extract_model_parameters(model_result)
  
  # 构建场景路径
  scenario_info <- construct_scenario_path(
    scenario_type = scenario_type,
    scenario_path = scenario_path,
    tau = model_result$model_info$tau,
    N = params$N,
    H = H
  )
  
  # 计算移动平均系数（Theorem 1）
  phi_coefficients <- compute_moving_average_coefficients(
    B_mean = params$B_mean,
    p = params$p,
    H = H,
    scenario_path = scenario_info$path
  )
  
  # 估计协方差矩阵
  covariance_matrices <- estimate_covariance_matrices(
    model_result = model_result,
    shock_type = shock_type
  )
  
  # 计算广义方差分解
  gvd_results <- compute_generalized_variance_decomposition(
    phi_coefficients = phi_coefficients,
    covariance_matrices = covariance_matrices,
    H = H,
    shock_type = shock_type,
    generalized = generalized
  )
  
  # 计算连通性度量
  connectivity_measures <- compute_connectivity_measures(
    gvd_matrix = gvd_results$gvd_matrix,
    N = params$N,
    normalization = normalization
  )
  
  # 返回完整结果
  return(structure(
    list(
      # 连通性矩阵
      pairwise_connectedness = connectivity_measures$pairwise,
      total_connectedness = connectivity_measures$total,
      directional_measures = connectivity_measures$directional,
      
      # 中间结果
      phi_coefficients = phi_coefficients,
      covariance_matrices = covariance_matrices,
      gvd_matrix = gvd_results$gvd_matrix,
      
      # 设置信息
      settings = list(
        shock_type = shock_type,
        H = H,
        scenario_type = scenario_type,
        tau = model_result$model_info$tau,
        normalization = normalization,
        generalized = generalized
      ),
      
      # 场景信息
      scenario = scenario_info,
      
      # 时间戳
      computation_time = Sys.time()
    ),
    class = "ando_connectivity_result"
  ))
}

# ============================================================================
# 输入验证
# ============================================================================

validate_connectivity_inputs <- function(model_result, shock_type, H, scenario_type) {
  
  # 检查模型结果类
  if (!inherits(model_result, "bqvar_result")) {
    stop("model_result必须是bqvar_result类对象")
  }
  
  # 检查冲击类型
  valid_shock_types <- c("idiosyncratic", "common", "combined")
  if (!shock_type %in% valid_shock_types) {
    stop(sprintf("shock_type必须是: %s", paste(valid_shock_types, collapse = ", ")))
  }
  
  # 检查预测步长
  if (H <= 0 || H > 100) {
    stop("H必须在1到100之间")
  }
  
  # 检查场景类型
  valid_scenario_types <- c("fixed", "custom", "historical")
  if (!scenario_type %in% valid_scenario_types) {
    stop(sprintf("scenario_type必须是: %s", paste(valid_scenario_types, collapse = ", ")))
  }
  
  return(TRUE)
}

# ============================================================================
# 参数提取
# ============================================================================

extract_model_parameters <- function(model_result) {
  
  # 提取后验均值
  B_mean <- model_result$posterior_summary$B$mean
  
  # 数据维度
  N <- model_result$model_info$N
  p <- model_result$model_info$p
  K <- model_result$model_info$K
  
  # 提取VAR系数（排除截距）
  if (p == 1) {
    # 一阶VAR
    Phi <- t(B_mean[, 2:(N+1)])  # N×N矩阵
    B_list <- list(Phi)
  } else {
    # 高阶VAR
    B_list <- list()
    for (h in 1:p) {
      col_start <- (h-1)*N + 2  # 跳过截距
      col_end <- col_start + N - 1
      B_list[[h]] <- t(B_mean[, col_start:col_end])
    }
  }
  
  # 提取因子结构
  if (!is.null(model_result$posterior_summary$factor_structure)) {
    Z_mean <- model_result$posterior_summary$factor_structure$Z_mean
  } else {
    Z_mean <- matrix(0, model_result$model_info$T_eff, N)
  }
  
  return(list(
    B_mean = B_mean,
    B_list = B_list,
    Z_mean = Z_mean,
    N = N,
    p = p,
    K = K
  ))
}

# ============================================================================
# 场景路径构建
# ============================================================================

construct_scenario_path <- function(scenario_type, scenario_path, tau, N, H) {
  
  if (scenario_type == "fixed") {
    # 固定分位数场景（所有时间点相同）
    path <- matrix(tau, H + 1, N)
    
    scenario_info <- list(
      type = "fixed",
      description = sprintf("固定分位数 τ = %.2f", tau),
      path = path
    )
    
  } else if (scenario_type == "custom" && !is.null(scenario_path)) {
    # 自定义场景
    if (!is.matrix(scenario_path) || nrow(scenario_path) != (H + 1) || ncol(scenario_path) != N) {
      stop(sprintf("自定义场景路径必须是 (%d, %d) 矩阵", H + 1, N))
    }
    
    scenario_info <- list(
      type = "custom",
      description = "用户自定义场景路径",
      path = scenario_path
    )
    
  } else if (scenario_type == "historical") {
    # 历史场景（需要历史数据）
    stop("历史场景需要额外数据，请使用construct_historical_scenario()函数")
    
  } else {
    stop("无法构建场景路径：检查scenario_type和scenario_path参数")
  }
  
  return(scenario_info)
}

# 构建历史危机场景
construct_historical_scenario <- function(
    Y, dates, crisis_start, crisis_end,
    H = 12, baseline_tau = 0.5
) {
  
  # 找到危机期间
  crisis_period <- which(dates >= crisis_start & dates <= crisis_end)
  
  if (length(crisis_period) == 0) {
    stop("在指定日期范围内未找到危机数据")
  }
  
  # 提取危机数据
  Y_crisis <- Y[crisis_period, , drop = FALSE]
  
  # 为每个资产计算历史分位数
  N <- ncol(Y)
  path <- matrix(NA, H + 1, N)
  
  for (i in 1:N) {
    # 计算整个样本的分位数
    tau_series <- ecdf(Y[, i])(Y_crisis[, i])
    
    # 对前H+1个观测值（或填充）
    n_crisis <- min(H + 1, length(tau_series))
    path[1:n_crisis, i] <- tau_series[1:n_crisis]
    
    # 如果危机期短于H，用最后一个值填充
    if (n_crisis < (H + 1)) {
      path[(n_crisis+1):(H+1), i] <- tau_series[n_crisis]
    }
  }
  
  return(list(
    type = "historical",
    description = sprintf("历史危机场景: %s 至 %s", 
                          format(crisis_start, "%Y-%m-%d"),
                          format(crisis_end, "%Y-%m-%d")),
    path = path,
    crisis_dates = dates[crisis_period],
    crisis_data = Y_crisis
  ))
}

# ============================================================================
# 移动平均系数计算 (Theorem 1)
# ============================================================================

compute_moving_average_coefficients <- function(B_list, p, H, scenario_path = NULL) {
  
  N <- nrow(B_list[[1]])
  
  # 初始化系数数组
  Phi <- array(0, dim = c(N, N, H + 1))
  Phi[, , 1] <- diag(N)  # Φ_0 = I
  
  # 递归计算移动平均系数
  # 对于分位数依赖的VAR，系数可能随时间变化
  # 这里简化处理：假设系数不随分位数变化
  
  for (h in 1:H) {
    Phi_sum <- matrix(0, N, N)
    
    for (j in 1:min(p, h)) {
      Phi_sum <- Phi_sum + B_list[[j]] %*% Phi[, , h - j + 1]
    }
    
    Phi[, , h + 1] <- Phi_sum
  }
  
  # 如果提供了场景路径，可以调整系数
  # （高级功能：分位数依赖的系数调整）
  if (!is.null(scenario_path)) {
    Phi_adjusted <- adjust_coefficients_for_scenario(Phi, scenario_path, B_list)
    return(Phi_adjusted)
  }
  
  return(Phi)
}

# 场景依赖的系数调整（高级功能）
adjust_coefficients_for_scenario <- function(Phi, scenario_path, B_list) {
  # 这里是占位符，实际实现需要：
  # 1. 为每个分位数点估计不同的VAR系数
  # 2. 根据场景路径插值系数
  # 3. 计算路径依赖的移动平均
  
  warning("场景依赖的系数调整是高级功能，当前使用固定系数")
  return(Phi)
}

# ============================================================================
# 协方差矩阵估计
# ============================================================================

estimate_covariance_matrices <- function(model_result, shock_type) {
  
  # 提取数据
  Y_t <- model_result$data$Y_t
  X <- model_result$data$X
  B_mean <- model_result$posterior_summary$B$mean
  
  # 计算残差
  fitted <- X %*% t(B_mean)
  residuals <- Y_t - fitted
  
  # 特异冲击协方差
  Omega_e <- cov(residuals)
  
  # 共同冲击协方差（来自因子结构）
  if (!is.null(model_result$posterior_summary$factor_structure)) {
    Z_mean <- model_result$posterior_summary$factor_structure$Z_mean
    Omega_z <- cov(Z_mean)
  } else {
    Omega_z <- matrix(0, ncol(Y_t), ncol(Y_t))
  }
  
  # 组合冲击协方差
  Omega_total <- Omega_e + Omega_z
  
  # 根据冲击类型返回相应的协方差矩阵
  if (shock_type == "idiosyncratic") {
    return(list(
      Omega = Omega_e,
      type = "idiosyncratic",
      description = "特异冲击协方差矩阵"
    ))
  } else if (shock_type == "common") {
    return(list(
      Omega = Omega_z,
      type = "common",
      description = "共同冲击协方差矩阵"
    ))
  } else {
    return(list(
      Omega = Omega_total,
      type = "combined",
      description = "组合冲击协方差矩阵"
    ))
  }
}

# ============================================================================
# 广义方差分解 (GVD)
# ============================================================================

compute_generalized_variance_decomposition <- function(
    phi_coefficients, covariance_matrices, H, shock_type, generalized = TRUE
) {
  
  N <- dim(phi_coefficients)[1]
  Omega <- covariance_matrices$Omega
  
  # 初始化GVD矩阵
  gvd_matrix <- matrix(0, N, N)
  
  # 计算分母：每个变量的总预测误差方差
  total_fev <- compute_total_forecast_error_variance(phi_coefficients, Omega, H)
  
  # 计算GVD
  for (i in 1:N) {
    for (j in 1:N) {
      numerator <- 0
      
      for (h in 0:(H-1)) {
        Phi_h <- phi_coefficients[, , h + 1]
        
        if (generalized) {
          # 广义方差分解（不依赖于变量顺序）
          omega_jj <- Omega[j, j]
          term <- (t(Phi_h[i, ]) %*% Omega %*% Phi_h[j, ])^2 / omega_jj
        } else {
          # 传统Cholesky分解（依赖于顺序）
          # 这里不实现，因为Ando (2024)使用广义方法
          term <- 0
        }
        
        numerator <- numerator + term
      }
      
      # GVD比例
      if (total_fev[i] > 0) {
        gvd_matrix[i, j] <- numerator / total_fev[i]
      }
    }
  }
  
  return(list(
    gvd_matrix = gvd_matrix,
    total_fev = total_fev,
    H = H,
    generalized = generalized
  ))
}

# 计算总预测误差方差
compute_total_forecast_error_variance <- function(phi_coefficients, Omega, H) {
  N <- dim(phi_coefficients)[1]
  total_fev <- numeric(N)
  
  for (i in 1:N) {
    fev_sum <- 0
    
    for (h in 0:(H-1)) {
      Phi_h <- phi_coefficients[, , h + 1]
      fev_sum <- fev_sum + t(Phi_h[i, ]) %*% Omega %*% Phi_h[i, ]
    }
    
    total_fev[i] <- fev_sum
  }
  
  return(total_fev)
}

# ============================================================================
# 连通性度量计算
# ============================================================================

compute_connectivity_measures <- function(gvd_matrix, N, normalization = TRUE) {
  
  # 原始GVD矩阵
  C_raw <- gvd_matrix
  
  # 行标准化（使每行和为1）
  if (normalization) {
    row_sums <- rowSums(C_raw)
    # 处理零和
    row_sums[row_sums == 0] <- 1
    C_norm <- C_raw / row_sums
  } else {
    C_norm <- C_raw
  }
  
  # 计算方向性连通性
  directional <- compute_directional_measures(C_norm, N)
  
  # 计算总连通性
  total <- compute_total_connectedness(C_norm, N)
  
  return(list(
    pairwise = C_norm,
    total = total,
    directional = directional,
    normalization = normalization
  ))
}

# 计算方向性连通性
compute_directional_measures <- function(C_norm, N) {
  
  # "To" 度量：对系统的影响
  TO <- colSums(C_norm) - diag(C_norm)
  
  # "From" 度量：从系统接收的影响
  FROM <- rowSums(C_norm) - diag(C_norm)
  
  # "Net" 度量：净溢出
  NET <- TO - FROM
  
  # "NPDC" 度量：净成对方向性连通性
  NPDC <- matrix(0, N, N)
  for (i in 1:N) {
    for (j in 1:N) {
      if (i != j) {
        NPDC[i, j] <- C_norm[i, j] - C_norm[j, i]
      }
    }
  }
  
  return(list(
    TO = TO,
    FROM = FROM,
    NET = NET,
    NPDC = NPDC,
    description = list(
      TO = "对其他变量的总影响（系统性重要性）",
      FROM = "从其他变量接收的总影响（脆弱性）",
      NET = "净溢出（正值为净贡献者，负值为净接收者）",
      NPDC = "净成对方向性连通性"
    )
  ))
}

# 计算总连通性
compute_total_connectedness <- function(C_norm, N) {
  
  # 总连通性指数（TCI）
  diag_sum <- sum(diag(C_norm))
  total_sum <- sum(C_norm)
  
  if (total_sum > 0) {
    TCI <- (total_sum - diag_sum) / total_sum * N / (N - 1)
  } else {
    TCI <- 0
  }
  
  # 网络密度
  network_density <- (total_sum - diag_sum) / (N * (N - 1))
  
  # 平均连通性
  mean_connectivity <- mean(C_norm[upper.tri(C_norm) | lower.tri(C_norm)])
  
  return(list(
    TCI = TCI,
    network_density = network_density,
    mean_connectivity = mean_connectivity,
    description = list(
      TCI = "总连通性指数（系统范围的风险溢出）",
      network_density = "网络密度（非对角线元素的平均值）",
      mean_connectivity = "平均成对连通性"
    )
  ))
}

# ============================================================================
# 批量连通性分析
# ============================================================================

batch_connectivity_analysis <- function(
    model_results,  # 不同分位数的模型结果列表
    shock_types = c("idiosyncratic", "common", "combined"),
    H = 12,
    scenario_type = "fixed",
    parallel = FALSE
) {
  
  # 初始化结果存储
  all_results <- list()
  
  # 提取分位数点
  tau_values <- sapply(model_results, function(x) x$model_info$tau)
  names(model_results) <- paste0("tau_", tau_values)
  
  # 并行或串行计算
  if (parallel && require(furrr)) {
    plan(multisession, workers = min(length(shock_types), parallel::detectCores() - 1))
    
    for (tau_name in names(model_results)) {
      model <- model_results[[tau_name]]
      tau <- model$model_info$tau
      
      tau_results <- list()
      
      # 并行计算不同冲击类型
      shock_results <- furrr::future_map(
        shock_types,
        function(st) {
          calculate_scenario_connectedness(
            model_result = model,
            shock_type = st,
            H = H,
            scenario_type = scenario_type
          )
        },
        .options = furrr::furrr_options(seed = TRUE)
      )
      
      names(shock_results) <- shock_types
      tau_results[[as.character(tau)]] <- shock_results
      
      all_results[[tau_name]] <- tau_results
    }
    
    plan(sequential)
    
  } else {
    # 串行计算
    for (tau_name in names(model_results)) {
      model <- model_results[[tau_name]]
      tau <- model$model_info$tau
      
      cat(sprintf("计算分位数 τ = %.2f 的连通性...\n", tau))
      
      tau_results <- list()
      
      for (st in shock_types) {
        cat(sprintf("  冲击类型: %s\n", st))
        
        conn_result <- calculate_scenario_connectedness(
          model_result = model,
          shock_type = st,
          H = H,
          scenario_type = scenario_type
        )
        
        tau_results[[st]] <- conn_result
      }
      
      all_results[[tau_name]] <- tau_results
    }
  }
  
  # 汇总结果
  summary <- summarize_batch_results(all_results)
  
  return(list(
    detailed_results = all_results,
    summary = summary,
    settings = list(
      tau_values = tau_values,
      shock_types = shock_types,
      H = H,
      scenario_type = scenario_type,
      parallel = parallel
    )
  ))
}

# 汇总批量结果
summarize_batch_results <- function(batch_results) {
  
  summary_list <- list()
  
  # 提取所有分位数的总连通性
  tci_matrix <- matrix(NA, 
                       nrow = length(batch_results),
                       ncol = length(batch_results[[1]]),
                       dimnames = list(
                         names(batch_results),
                         names(batch_results[[1]])
                       ))
  
  for (tau_name in names(batch_results)) {
    for (shock_type in names(batch_results[[tau_name]])) {
      result <- batch_results[[tau_name]][[shock_type]]
      tci_matrix[tau_name, shock_type] <- result$total_connectedness$TCI
    }
  }
  
  # 计算统计摘要
  stats_summary <- list(
    mean_by_tau = rowMeans(tci_matrix, na.rm = TRUE),
    mean_by_shock = colMeans(tci_matrix, na.rm = TRUE),
    range_by_tau = apply(tci_matrix, 1, function(x) diff(range(x, na.rm = TRUE))),
    range_by_shock = apply(tci_matrix, 2, function(x) diff(range(x, na.rm = TRUE)))
  )
  
  # 识别系统性重要变量
  systemic_importance <- identify_systemic_importance(batch_results)
  
  return(list(
    TCI_matrix = tci_matrix,
    statistics = stats_summary,
    systemic_importance = systemic_importance
  ))
}

# 识别系统性重要性
identify_systemic_importance <- function(batch_results) {
  
  # 初始化存储
  N <- nrow(batch_results[[1]][[1]]$pairwise_connectedness)
  tau_names <- names(batch_results)
  shock_types <- names(batch_results[[1]])
  
  # 计算平均TO和NET度量
  avg_TO <- matrix(0, N, length(tau_names))
  avg_NET <- matrix(0, N, length(tau_names))
  
  colnames(avg_TO) <- colnames(avg_NET) <- tau_names
  rownames(avg_TO) <- rownames(avg_NET) <- paste0("Asset_", 1:N)
  
  for (i in seq_along(tau_names)) {
    tau_name <- tau_names[i]
    
    # 平均跨冲击类型
    for (st in shock_types) {
      result <- batch_results[[tau_name]][[st]]
      avg_TO[, i] <- avg_TO[, i] + result$directional_measures$TO
      avg_NET[, i] <- avg_NET[, i] + result$directional_measures$NET
    }
    
    avg_TO[, i] <- avg_TO[, i] / length(shock_types)
    avg_NET[, i] <- avg_NET[, i] / length(shock_types)
  }
  
  # 识别系统性重要机构
  systemic_rank <- list()
  
  for (i in seq_along(tau_names)) {
    # 基于TO度量的排名
    TO_rank <- rank(-avg_TO[, i], ties.method = "average")
    NET_rank <- rank(-avg_NET[, i], ties.method = "average")
    
    # 综合排名（加权平均）
    combined_rank <- 0.7 * TO_rank + 0.3 * NET_rank
    
    systemic_rank[[tau_names[i]]] <- list(
      TO = TO_rank,
      NET = NET_rank,
      combined = rank(combined_rank, ties.method = "average"),
      top_5_TO = order(avg_TO[, i], decreasing = TRUE)[1:5],
      top_5_NET = order(avg_NET[, i], decreasing = TRUE)[1:5]
    )
  }
  
  return(list(
    average_TO = avg_TO,
    average_NET = avg_NET,
    rankings = systemic_rank,
    description = "基于TO（系统性重要性）和NET（净溢出）的排名"
  ))
}

# ============================================================================
# 连通性结果的可视化辅助函数
# ============================================================================

# 提取连通性矩阵用于网络可视化
extract_connectivity_matrix <- function(connectivity_result, 
                                        type = "pairwise",
                                        threshold = 0.05) {
  
  if (type == "pairwise") {
    C <- connectivity_result$pairwise_connectedness
  } else if (type == "npdc") {
    C <- connectivity_result$directional_measures$NPDC
  } else {
    stop("type必须是 'pairwise' 或 'npdc'")
  }
  
  # 应用阈值
  C[abs(C) < threshold] <- 0
  
  # 设置对角线为0（自连接）
  diag(C) <- 0
  
  return(C)
}

# 生成连通性表格
generate_connectivity_table <- function(connectivity_result, 
                                        asset_names = NULL,
                                        format = "dataframe") {
  
  N <- nrow(connectivity_result$pairwise_connectedness)
  
  if (is.null(asset_names)) {
    asset_names <- paste0("Asset_", 1:N)
  }
  
  # 创建成对连通性表格
  pairwise_df <- as.data.frame(connectivity_result$pairwise_connectedness)
  colnames(pairwise_df) <- rownames(pairwise_df) <- asset_names
  
  # 创建方向性度量表格
  directional_df <- data.frame(
    Asset = asset_names,
    TO = connectivity_result$directional_measures$TO,
    FROM = connectivity_result$directional_measures$FROM,
    NET = connectivity_result$directional_measures$NET,
    stringsAsFactors = FALSE
  )
  
  # 总连通性表格
  total_df <- data.frame(
    Measure = c("Total Connectedness Index", 
                "Network Density", 
                "Mean Connectivity"),
    Value = c(connectivity_result$total_connectedness$TCI,
              connectivity_result$total_connectedness$network_density,
              connectivity_result$total_connectedness$mean_connectivity)
  )
  
  if (format == "latex") {
    # 生成LaTeX表格
    library(xtable)
    
    tables <- list(
      pairwise = xtable(pairwise_df, 
                        caption = "Pairwise Connectedness Matrix",
                        digits = 4),
      directional = xtable(directional_df,
                           caption = "Directional Connectedness Measures",
                           digits = 4),
      total = xtable(total_df,
                     caption = "Total Connectivity Measures",
                     digits = 4)
    )
    
    return(tables)
    
  } else {
    # 返回数据框列表
    return(list(
      pairwise = pairwise_df,
      directional = directional_df,
      total = total_df,
      settings = connectivity_result$settings
    ))
  }
}