# ============================================================================
# 文件: config/helpers.R
# 功能: 辅助函数（日志、数据加载等）
# ============================================================================

# ============================================================================
# 日志函数
# ============================================================================

init_logging <- function(log_file) {
  # 创建日志目录
  log_dir <- dirname(log_file)
  if (!dir.exists(log_dir)) {
    dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  }
  
  # 打开日志文件连接
  log_conn <- file(log_file, open = "wt", encoding = "UTF-8")
  
  # 写入初始信息
  cat(sprintf("%s\n", strrep("=", 60)), file = log_conn, append = FALSE)
  cat(sprintf("分析开始时间: %s\n", Sys.time()), file = log_conn, append = TRUE)
  cat(sprintf("%s\n", strrep("=", 60)), file = log_conn, append = TRUE)
  
  return(log_conn)
}

cat_to_log <- function(message, log_conn) {
  if (!is.null(log_conn) && isOpen(log_conn)) {
    cat(message, file = log_conn, append = TRUE)
    cat("\n", file = log_conn, append = TRUE)
  }
  cat(message, "\n")
}

close_logging <- function(log_conn) {
  if (!is.null(log_conn) && isOpen(log_conn)) {
    cat(sprintf("\n分析结束时间: %s\n", Sys.time()), file = log_conn, append = TRUE)
    cat(sprintf("%s\n", strrep("=", 60)), file = log_conn, append = TRUE)
    close(log_conn)
  }
}

# ============================================================================
# 数据加载函数
# ============================================================================

load_and_preprocess_data <- function(
  file_path,
  date_col = "date",
  scale_data = TRUE,
  remove_outliers = TRUE
) {
  
  # 检查文件是否存在
  if (!file.exists(file_path)) {
    stop(sprintf("数据文件不存在: %s", file_path))
  }
  
  # 读取数据
  if (grepl("\\.csv$", file_path, ignore.case = TRUE)) {
    data <- read.csv(file_path, stringsAsFactors = FALSE)
  } else if (grepl("\\.xlsx?$", file_path, ignore.case = TRUE)) {
    if (!require(readxl)) {
      install.packages("readxl")
      library(readxl)
    }
    data <- read_excel(file_path)
  } else {
    stop("不支持的文件格式，请使用CSV或Excel文件")
  }
  
  # 提取日期列
  if (!date_col %in% colnames(data)) {
    stop(sprintf("日期列 '%s' 不存在", date_col))
  }
  
  dates <- as.Date(data[[date_col]])
  
  # 提取数值列（排除日期列）
  numeric_cols <- sapply(data, is.numeric)
  numeric_cols[date_col] <- FALSE
  
  Y <- as.matrix(data[, numeric_cols, drop = FALSE])
  colnames(Y) <- colnames(data)[numeric_cols]
  
  # 移除缺失值
  complete_cases <- complete.cases(Y)
  if (!all(complete_cases)) {
    warning(sprintf("移除了 %d 行包含缺失值的观测", sum(!complete_cases)))
    Y <- Y[complete_cases, , drop = FALSE]
    dates <- dates[complete_cases]
  }
  
  # 移除异常值（可选）
  if (remove_outliers) {
    outliers <- detect_outliers(Y)
    if (any(outliers)) {
      warning(sprintf("移除了 %d 个异常值观测", sum(outliers)))
      Y <- Y[!outliers, , drop = FALSE]
      dates <- dates[!outliers]
    }
  }
  
  # 标准化数据（可选）
  if (scale_data) {
    Y <- scale(Y)
    attr(Y, "scaled:center") <- NULL
    attr(Y, "scaled:scale") <- NULL
  }
  
  # 提取资产名称
  asset_names <- colnames(Y)
  if (is.null(asset_names)) {
    asset_names <- paste0("Asset_", 1:ncol(Y))
  }
  
  return(list(
    Y_matrix = Y,
    dates = dates,
    asset_names = asset_names,
    n_obs = nrow(Y),
    n_assets = ncol(Y)
  ))
}

detect_outliers <- function(Y, threshold = 4) {
  # 使用Z-score方法检测异常值
  z_scores <- abs(scale(Y))
  outliers <- apply(z_scores, 1, function(x) any(x > threshold, na.rm = TRUE))
  return(outliers)
}

# ============================================================================
# 滚动窗口分析函数
# ============================================================================

rolling_window_analysis <- function(
  Y,
  dates,
  window_size = 200,
  step_size = 20,
  tau_sequence = c(0.05, 0.25, 0.5, 0.75, 0.95),
  shock_types = c("idiosyncratic", "common", "combined"),
  parallel = FALSE,
  n_cores = 4
) {
  
  T_total <- nrow(Y)
  N <- ncol(Y)
  
  if (window_size >= T_total) {
    stop("窗口大小必须小于总样本量")
  }
  
  # 计算窗口数量
  n_windows <- floor((T_total - window_size) / step_size) + 1
  
  cat(sprintf("滚动窗口分析: %d 个窗口，窗口大小 = %d，步长 = %d\n", 
              n_windows, window_size, step_size))
  
  # 初始化存储
  rolling_results <- list()
  ts_connectedness <- array(NA, dim = c(n_windows, length(tau_sequence), length(shock_types)),
                            dimnames = list(
                              window = 1:n_windows,
                              tau = tau_sequence,
                              shock = shock_types
                            ))
  
  window_dates <- rep(NA, n_windows)
  
  # 逐个窗口分析
  for (w in 1:n_windows) {
    start_idx <- (w - 1) * step_size + 1
    end_idx <- min(start_idx + window_size - 1, T_total)
    
    if (end_idx - start_idx + 1 < window_size * 0.8) {
      next  # 跳过太小的窗口
    }
    
    cat(sprintf("处理窗口 %d/%d: 观测 %d-%d\n", w, n_windows, start_idx, end_idx))
    
    Y_window <- Y[start_idx:end_idx, , drop = FALSE]
    dates_window <- dates[start_idx:end_idx]
    window_dates[w] <- dates_window[length(dates_window)]
    
    # 对每个分位数估计模型（简化：只估计第一个分位数）
    tau <- tau_sequence[1]
    
    tryCatch({
      # 估计模型（使用较少迭代以加快速度）
      model_result <- bayesian_nuclear_norm_qvar(
        Y = Y_window,
        tau = tau,
        p = 1,
        n_mcmc = 2000,  # 减少迭代次数
        n_burn = 500,
        n_chains = 1,  # 单链以加快速度
        parallel = FALSE,
        verbose = FALSE
      )
      
      # 计算连通性
      for (st_idx in seq_along(shock_types)) {
        st <- shock_types[st_idx]
        conn_result <- calculate_scenario_connectedness(
          model_result = model_result,
          shock_type = st,
          H = 12,
          scenario_type = "fixed"
        )
        
        ts_connectedness[w, 1, st_idx] <- conn_result$total_connectedness$TCI
      }
      
    }, error = function(e) {
      warning(sprintf("窗口 %d 分析失败: %s", w, e$message))
    })
  }
  
  return(list(
    ts_connectedness = ts_connectedness,
    dates = window_dates,
    window_size = window_size,
    step_size = step_size,
    n_windows = n_windows
  ))
}

# ============================================================================
# 报告生成函数（占位符，需要完整实现）
# ============================================================================

generate_comprehensive_report <- function(
  qvar_results,
  connectivity_results,
  rolling_results = NULL,
  scenario_results = NULL,
  asset_names,
  dates,
  output_dir = "reports"
) {
  cat("生成综合报告...\n")
  cat("注意：此函数需要完整实现\n")
  # TODO: 实现完整的报告生成逻辑
}

generate_academic_tables <- function(
  connectivity_results,
  asset_names,
  output_file = "tables/academic_tables.tex"
) {
  cat("生成学术表格...\n")
  cat("注意：此函数需要完整实现\n")
  # TODO: 实现LaTeX表格生成逻辑
}

generate_dynamic_report <- function(rolling_results, output_file) {
  cat("生成动态分析报告...\n")
  cat("注意：此函数需要完整实现\n")
  # TODO: 实现动态报告生成逻辑
}

generate_scenario_report <- function(scenario_results, output_file) {
  cat("生成场景分析报告...\n")
  cat("注意：此函数需要完整实现\n")
  # TODO: 实现场景报告生成逻辑
}

generate_sensitivity_report <- function(sensitivity_results, output_file) {
  cat("生成敏感性分析报告...\n")
  cat("注意：此函数需要完整实现\n")
  # TODO: 实现敏感性报告生成逻辑
}

# ============================================================================
# 敏感性分析函数（简化版）
# ============================================================================

sensitivity_analysis <- function(
  Y,
  tau = 0.95,
  parameter_grid = list(
    kappa_prior = list(
      weak = c(0.5, 0.1),
      moderate = c(1, 0.1),
      strong = c(2, 0.1)
    ),
    var_lags = c(1, 2),
    forecast_horizon = c(5, 10, 20)
  ),
  n_mcmc = 2000,
  n_burn = 500,
  parallel = TRUE
) {
  
  cat("开始敏感性分析...\n")
  cat("注意：这是简化版本，完整实现需要更多计算资源\n")
  
  results <- list()
  
  # 简化：只运行一个参数组合
  kappa_name <- names(parameter_grid$kappa_prior)[1]
  p <- parameter_grid$var_lags[1]
  H <- parameter_grid$forecast_horizon[2]
  
  cat(sprintf("运行: kappa=%s, p=%d, H=%d\n", kappa_name, p, H))
  
  tryCatch({
    model <- bayesian_nuclear_norm_qvar(
      Y = Y,
      tau = tau,
      p = p,
      n_mcmc = n_mcmc,
      n_burn = n_burn,
      kappa_prior = parameter_grid$kappa_prior[[kappa_name]]
    )
    
    connectivity <- calculate_scenario_connectedness(
      model_result = model,
      shock_type = "combined",
      H = H
    )
    
    results[[paste(kappa_name, p, H, sep = "_")]] <- list(
      parameters = list(kappa_prior = kappa_name, p = p, H = H),
      TCI = connectivity$total_connectedness$TCI,
      model = model,
      connectivity = connectivity
    )
    
  }, error = function(e) {
    cat(sprintf("错误: %s\n", e$message))
  })
  
  return(list(
    detailed_results = results,
    analysis_date = Sys.time()
  ))
}

