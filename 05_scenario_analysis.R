# ============================================================================
# 文件: 05_scenario_analysis.R
# 功能: 场景依赖分析和危机情景模拟
# ============================================================================

# 加载必要包
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  zoo, lubridate, forecast, tidyr, dplyr,
  purrr, furrr, future, progress, ggplot2
)

# ============================================================================
# 主函数: 场景依赖分析
# ============================================================================

scenario_dependent_analysis <- function(
  qvar_results,
  scenario_path,
  H = 12,
  baseline_tau = 0.5,
  comparison_type = "absolute",
  confidence_level = 0.95,
  parallel = FALSE
) {
  
  # 输入验证
  validate_scenario_inputs(qvar_results, scenario_path, H)
  
  # 提取基本参数
  N <- qvar_results[[1]]$model_info$N
  tau <- qvar_results[[1]]$model_info$tau
  
  # 1. 基准场景分析（中性分位数）
  cat("步骤1: 计算基准场景连通性...\n")
  baseline_result <- calculate_baseline_connectivity(
    qvar_results = qvar_results,
    baseline_tau = baseline_tau,
    H = H
  )
  
  # 2. 目标场景分析
  cat("步骤2: 计算目标场景连通性...\n")
  target_result <- calculate_scenario_connectivity(
    qvar_results = qvar_results,
    scenario_path = scenario_path,
    H = H
  )
  
  # 3. 场景对比分析
  cat("步骤3: 进行场景对比分析...\n")
  comparison_result <- compare_scenarios(
    baseline = baseline_result,
    target = target_result,
    comparison_type = comparison_type,
    confidence_level = confidence_level
  )
  
  # 4. 冲击分解分析
  cat("步骤4: 进行冲击分解分析...\n")
  shock_decomposition <- decompose_scenario_shocks(
    baseline_result = baseline_result,
    target_result = target_result,
    scenario_path = scenario_path
  )
  
  # 5. 脆弱性分析
  cat("步骤5: 进行脆弱性分析...\n")
  vulnerability_analysis <- analyze_vulnerability(
    comparison_result = comparison_result,
    threshold = 0.1
  )
  
  # 返回完整结果
  return(structure(
    list(
      scenario_info = list(
        type = scenario_path$type,
        description = scenario_path$description,
        H = H,
        baseline_tau = baseline_tau
      ),
      baseline_analysis = baseline_result,
      target_analysis = target_result,
      scenario_comparison = comparison_result,
      shock_decomposition = shock_decomposition,
      vulnerability_analysis = vulnerability_analysis,
      summary = summarize_scenario_analysis(
        baseline_result,
        target_result,
        comparison_result
      ),
      analysis_time = Sys.time()
    ),
    class = "scenario_analysis_result"
  ))
}

# ============================================================================
# 输入验证
# ============================================================================

validate_scenario_inputs <- function(qvar_results, scenario_path, H) {
  if (!is.list(qvar_results)) {
    stop("qvar_results必须是列表")
  }
  
  if (!is.list(scenario_path)) {
    stop("scenario_path必须是列表，包含$type、$description和$path")
  }
  
  if (!"path" %in% names(scenario_path)) {
    stop("scenario_path必须包含$path元素")
  }
  
  if (!is.matrix(scenario_path$path)) {
    stop("scenario_path$path必须是矩阵")
  }
  
  N <- qvar_results[[1]]$model_info$N
  if (ncol(scenario_path$path) != N) {
    stop(sprintf("场景路径列数(%d)必须等于资产数量(%d)", 
                 ncol(scenario_path$path), N))
  }
  
  if (nrow(scenario_path$path) != (H + 1)) {
    stop(sprintf("场景路径行数(%d)必须等于H+1(%d)", 
                 nrow(scenario_path$path), H + 1))
  }
  
  if (any(scenario_path$path < 0 | scenario_path$path > 1, na.rm = TRUE)) {
    warning("场景路径包含超出[0,1]范围的分位数，将进行截断")
    scenario_path$path <- pmin(pmax(scenario_path$path, 0), 1)
  }
  
  return(TRUE)
}

# ============================================================================
# 基准场景连通性计算
# ============================================================================

calculate_baseline_connectivity <- function(
  qvar_results,
  baseline_tau = 0.5,
  H = 12
) {
  # 使用最接近baseline_tau的模型结果
  tau_values <- sapply(qvar_results, function(x) x$model_info$tau)
  closest_idx <- which.min(abs(tau_values - baseline_tau))
  model_result <- qvar_results[[closest_idx]]
  
  # 创建固定分位数场景
  baseline_scenario <- list(
    type = "fixed",
    description = sprintf("Baseline scenario (τ = %.2f)", baseline_tau),
    path = matrix(baseline_tau, H + 1, model_result$model_info$N)
  )
  
  # 计算连通性（三种冲击类型）
  baseline_results <- list()
  shock_types <- c("idiosyncratic", "common", "combined")
  
  for (st in shock_types) {
    conn <- calculate_scenario_connectedness(
      model_result = model_result,
      shock_type = st,
      H = H,
      scenario_type = "custom",
      scenario_path = baseline_scenario$path
    )
    baseline_results[[st]] <- conn
  }
  
  return(list(
    tau = baseline_tau,
    scenario = baseline_scenario,
    connectivity = baseline_results,
    summary = summarize_connectivity_results(baseline_results)
  ))
}

# ============================================================================
# 目标场景连通性计算
# ============================================================================

calculate_scenario_connectivity <- function(
  qvar_results,
  scenario_path,
  H = 12
) {
  # 使用第一个模型结果（或根据场景选择）
  model_result <- qvar_results[[1]]
  
  target_results <- list()
  shock_types <- c("idiosyncratic", "common", "combined")
  
  for (st in shock_types) {
    conn <- calculate_scenario_connectedness(
      model_result = model_result,
      shock_type = st,
      H = H,
      scenario_type = "custom",
      scenario_path = scenario_path$path
    )
    target_results[[st]] <- conn
  }
  
  return(list(
    scenario = scenario_path,
    connectivity = target_results,
    summary = summarize_connectivity_results(target_results)
  ))
}

# ============================================================================
# 场景对比分析
# ============================================================================

compare_scenarios <- function(
  baseline,
  target,
  comparison_type = "absolute",
  confidence_level = 0.95
) {
  N <- nrow(target$connectivity$combined$pairwise_connectedness)
  
  comparison_matrices <- list()
  statistical_tests <- list()
  
  shock_types <- c("idiosyncratic", "common", "combined")
  
  for (st in shock_types) {
    baseline_conn <- baseline$connectivity[[st]]$pairwise_connectedness
    target_conn <- target$connectivity[[st]]$pairwise_connectedness
    
    if (comparison_type == "absolute") {
      diff_matrix <- target_conn - baseline_conn
    } else if (comparison_type == "relative") {
      baseline_adj <- baseline_conn
      baseline_adj[baseline_adj == 0] <- 1e-8
      diff_matrix <- (target_conn - baseline_conn) / abs(baseline_adj) * 100
    } else if (comparison_type == "log_ratio") {
      baseline_adj <- pmax(baseline_conn, 1e-8)
      target_adj <- pmax(target_conn, 1e-8)
      diff_matrix <- log(target_adj / baseline_adj)
    }
    
    significance_matrix <- matrix(0, N, N)
    threshold <- 1 / sqrt(N)
    significance_matrix[abs(diff_matrix) > threshold] <- 1
    
    comparison_matrices[[st]] <- list(
      difference = diff_matrix,
      significance = significance_matrix,
      baseline = baseline_conn,
      target = target_conn
    )
    
    statistical_tests[[st]] <- list(
      mean_difference = mean(diff_matrix),
      sd_difference = sd(as.vector(diff_matrix)),
      max_increase = max(diff_matrix),
      max_decrease = min(diff_matrix),
      proportion_significant = mean(significance_matrix)
    )
  }
  
  overall_comparison <- compare_overall_connectivity(baseline, target)
  
  return(list(
    comparison_type = comparison_type,
    matrices = comparison_matrices,
    statistical_tests = statistical_tests,
    overall_comparison = overall_comparison,
    confidence_level = confidence_level
  ))
}

compare_overall_connectivity <- function(baseline, target) {
  comparison_stats <- data.frame()
  
  shock_types <- c("idiosyncratic", "common", "combined")
  
  for (st in shock_types) {
    baseline_tci <- baseline$connectivity[[st]]$total_connectedness$TCI
    target_tci <- target$connectivity[[st]]$total_connectedness$TCI
    
    comparison_stats <- rbind(comparison_stats, data.frame(
      shock_type = st,
      baseline_TCI = baseline_tci,
      target_TCI = target_tci,
      absolute_change = target_tci - baseline_tci,
      relative_change = ifelse(baseline_tci != 0, 
                               (target_tci - baseline_tci) / abs(baseline_tci) * 100,
                               NA),
      stringsAsFactors = FALSE
    ))
  }
  
  return(comparison_stats)
}

# ============================================================================
# 冲击分解分析
# ============================================================================

decompose_scenario_shocks <- function(
  baseline_result,
  target_result,
  scenario_path
) {
  N <- nrow(target_result$connectivity$combined$pairwise_connectedness)
  
  decomposition <- list()
  
  for (i in 1:N) {
    for (j in 1:N) {
      if (i != j) {
        idiosyncratic_change <- 
          target_result$connectivity$idiosyncratic$pairwise_connectedness[i, j] -
          baseline_result$connectivity$idiosyncratic$pairwise_connectedness[i, j]
        
        common_change <- 
          target_result$connectivity$common$pairwise_connectedness[i, j] -
          baseline_result$connectivity$common$pairwise_connectedness[i, j]
        
        total_change <- 
          target_result$connectivity$combined$pairwise_connectedness[i, j] -
          baseline_result$connectivity$combined$pairwise_connectedness[i, j]
        
        if (abs(total_change) > 1e-8) {
          idiosyncratic_share <- idiosyncratic_change / total_change
          common_share <- common_change / total_change
        } else {
          idiosyncratic_share <- 0
          common_share <- 0
        }
        
        decomposition[[paste0(i, "_", j)]] <- list(
          from = i,
          to = j,
          total_change = total_change,
          idiosyncratic_change = idiosyncratic_change,
          common_change = common_change,
          idiosyncratic_share = idiosyncratic_share,
          common_share = common_share,
          dominant_shock = ifelse(abs(idiosyncratic_change) > abs(common_change),
                                  "idiosyncratic", "common")
        )
      }
    }
  }
  
  summary_stats <- list(
    mean_idiosyncratic_share = mean(sapply(decomposition, function(x) x$idiosyncratic_share), na.rm = TRUE),
    mean_common_share = mean(sapply(decomposition, function(x) x$common_share), na.rm = TRUE),
    proportion_idiosyncratic_dominant = mean(sapply(decomposition, function(x) x$dominant_shock == "idiosyncratic")),
    proportion_common_dominant = mean(sapply(decomposition, function(x) x$dominant_shock == "common"))
  )
  
  return(list(
    detailed_decomposition = decomposition,
    summary_stats = summary_stats
  ))
}

# ============================================================================
# 脆弱性分析
# ============================================================================

analyze_vulnerability <- function(
  comparison_result,
  threshold = 0.1
) {
  N <- nrow(comparison_result$matrices$combined$difference)
  
  vulnerability_analysis <- list()
  
  for (st in c("idiosyncratic", "common", "combined")) {
    diff_matrix <- comparison_result$matrices[[st]]$difference
    
    from_changes <- rowSums(diff_matrix)
    to_changes <- colSums(diff_matrix)
    
    high_vulnerability <- which(from_changes > threshold)
    high_systemic <- which(to_changes > threshold)
    
    vulnerability_rank <- order(from_changes, decreasing = TRUE)
    systemic_rank <- order(to_changes, decreasing = TRUE)
    
    vulnerability_analysis[[st]] <- list(
      from_changes = from_changes,
      to_changes = to_changes,
      high_vulnerability = high_vulnerability,
      high_systemic = high_systemic,
      vulnerability_rank = vulnerability_rank,
      systemic_rank = systemic_rank,
      mean_from_change = mean(from_changes),
      mean_to_change = mean(to_changes)
    )
  }
  
  cross_shock_vulnerability <- analyze_cross_shock_vulnerability(vulnerability_analysis)
  
  return(list(
    by_shock_type = vulnerability_analysis,
    cross_shock = cross_shock_vulnerability,
    threshold = threshold
  ))
}

analyze_cross_shock_vulnerability <- function(vulnerability_analysis) {
  N <- length(vulnerability_analysis$combined$from_changes)
  
  combined_vulnerability <- matrix(0, N, 3)
  colnames(combined_vulnerability) <- c("idiosyncratic", "common", "combined")
  
  for (st in colnames(combined_vulnerability)) {
    combined_vulnerability[, st] <- vulnerability_analysis[[st]]$from_changes
  }
  
  weights <- c(0.3, 0.3, 0.4)
  overall_vulnerability <- combined_vulnerability %*% weights
  
  overall_rank <- order(overall_vulnerability, decreasing = TRUE)
  
  return(list(
    combined_vulnerability = combined_vulnerability,
    overall_vulnerability = overall_vulnerability,
    overall_rank = overall_rank,
    top_vulnerable = overall_rank[1:min(5, N)]
  ))
}

# ============================================================================
# 汇总函数
# ============================================================================

summarize_connectivity_results <- function(connectivity_results) {
  summary_df <- data.frame()
  
  for (st in names(connectivity_results)) {
    result <- connectivity_results[[st]]
    
    summary_df <- rbind(summary_df, data.frame(
      shock_type = st,
      total_connectedness = result$total_connectedness$TCI,
      network_density = result$total_connectedness$network_density,
      mean_pairwise = mean(result$pairwise_connectedness[upper.tri(result$pairwise_connectedness)]),
      max_to = max(result$directional_measures$TO),
      max_from = max(result$directional_measures$FROM),
      mean_net = mean(result$directional_measures$NET),
      stringsAsFactors = FALSE
    ))
  }
  
  return(summary_df)
}

summarize_scenario_analysis <- function(baseline_result, target_result, comparison_result) {
  tci_changes <- comparison_result$overall_comparison
  
  key_findings <- list(
    largest_increase = max(tci_changes$absolute_change, na.rm = TRUE),
    largest_decrease = min(tci_changes$absolute_change, na.rm = TRUE),
    most_sensitive_shock = tci_changes$shock_type[which.max(abs(tci_changes$absolute_change))],
    average_change = mean(tci_changes$absolute_change, na.rm = TRUE)
  )
  
  policy_implications <- generate_policy_implications(
    tci_changes,
    comparison_result$matrices$combined$difference
  )
  
  return(list(
    tci_changes = tci_changes,
    key_findings = key_findings,
    policy_implications = policy_implications
  ))
}

generate_policy_implications <- function(tci_changes, diff_matrix) {
  implications <- list()
  
  if (any(tci_changes$absolute_change > 0.1)) {
    implications$high_risk <- "系统总体连通性显著增加，系统性风险上升，需要加强宏观审慎监管"
  }
  
  if (tci_changes$absolute_change[tci_changes$shock_type == "idiosyncratic"] > 
      tci_changes$absolute_change[tci_changes$shock_type == "common"]) {
    implications$shock_type <- "特异冲击影响大于共同冲击，需关注个体机构风险管理"
  } else {
    implications$shock_type <- "共同冲击影响大于特异冲击，需关注系统性风险因素"
  }
  
  network_asymmetry <- mean(abs(diff_matrix - t(diff_matrix)))
  if (network_asymmetry > 0.05) {
    implications$network_structure <- "网络结构发生非对称变化，传染路径可能改变"
  }
  
  return(implications)
}

# ============================================================================
# 危机场景构建函数
# ============================================================================

construct_crisis_scenario <- function(
  Y, dates,
  crisis_type = "covid",
  crisis_start = NULL,
  crisis_end = NULL,
  H = 12,
  severity = "severe"
) {
  
  N <- ncol(Y)
  T_total <- nrow(Y)
  
  if (is.null(crisis_start) || is.null(crisis_end)) {
    if (crisis_type == "covid") {
      crisis_start <- as.Date("2020-03-01")
      crisis_end <- as.Date("2020-04-30")
    } else if (crisis_type == "lehman") {
      crisis_start <- as.Date("2008-09-15")
      crisis_end <- as.Date("2008-12-31")
    } else if (crisis_type == "repo") {
      crisis_start <- as.Date("2019-09-17")
      crisis_end <- as.Date("2019-10-10")
    } else {
      crisis_period <- identify_extreme_period(Y, severity)
      crisis_start <- dates[crisis_period$start]
      crisis_end <- dates[crisis_period$end]
    }
  }
  
  crisis_idx <- which(dates >= crisis_start & dates <= crisis_end)
  
  if (length(crisis_idx) == 0) {
    stop("在指定期间内未找到危机数据")
  }
  
  Y_crisis <- Y[crisis_idx, , drop = FALSE]
  
  scenario_path <- matrix(NA, H + 1, N)
  
  for (i in 1:N) {
    historical_quantiles <- ecdf(Y[, i])(Y_crisis[, i])
    
    n_points <- min(H + 1, length(historical_quantiles))
    scenario_path[1:n_points, i] <- historical_quantiles[1:n_points]
    
    if (n_points < (H + 1)) {
      scenario_path[(n_points+1):(H+1), i] <- historical_quantiles[n_points]
    }
  }
  
  if (severity == "extreme") {
    scenario_path <- pmin(pmax(scenario_path * 1.5 - 0.25, 0), 1)
  } else if (severity == "moderate") {
    scenario_path <- 0.5 + (scenario_path - 0.5) * 0.7
  }
  
  return(list(
    type = "historical_crisis",
    description = sprintf("%s crisis (%s to %s) - %s severity", 
                          crisis_type,
                          format(crisis_start, "%Y-%m-%d"),
                          format(crisis_end, "%Y-%m-%d"),
                          severity),
    path = scenario_path,
    crisis_dates = dates[crisis_idx],
    crisis_data = Y_crisis,
    severity = severity,
    crisis_type = crisis_type
  ))
}

identify_extreme_period <- function(Y, severity = "severe") {
  T_total <- nrow(Y)
  
  volatility <- apply(Y, 2, function(x) {
    returns <- diff(log(x + 1))
    sd(returns, na.rm = TRUE)
  })
  
  start_idx <- max(1, floor(T_total * 0.1))
  end_idx <- min(T_total, start_idx + 60)
  
  return(list(
    start = start_idx,
    end = end_idx,
    mean_volatility = mean(volatility)
  ))
}

