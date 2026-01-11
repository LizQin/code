# ============================================================================
# 文件: 01_main_analysis.R
# 功能: Ando (2024) 精确复现主流程
# ============================================================================

# 清空环境
rm(list = ls())
gc()

# 设置工作目录
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

# 加载配置
source("config/project_config.R")
source("config/helpers.R")

# 加载自定义函数
source("02_bayesian_qvar.R")
source("03_connectedness_metrics.R")
source("04_visualization_diagnostics.R")
source("05_scenario_analysis.R")

# 初始化日志
log_file <- init_logging(LOG_FILE)

# 步骤1: 数据准备
# ----------------------------------------------------------------------------
cat_to_log("步骤1: 数据准备与预处理", log_file)

data <- load_and_preprocess_data(
  file_path = DATA_FILE,
  date_col = DATE_COL,
  scale_data = SCALE_DATA,
  remove_outliers = REMOVE_OUTLIERS
)

Y <- data$Y_matrix
dates <- data$dates
asset_names <- data$asset_names

cat_to_log(sprintf("数据维度: %d 时间点 × %d 资产", nrow(Y), ncol(Y)), log_file)
cat_to_log(sprintf("时间范围: %s 至 %s", 
                   format(dates[1], "%Y-%m-%d"),
                   format(dates[length(dates)], "%Y-%m-%d")), log_file)

# 步骤2: 运行贝叶斯核范数QVAR估计
# ----------------------------------------------------------------------------
cat_to_log("\n步骤2: 贝叶斯核范数QVAR估计", log_file)

tau_values <- c(0.05, 0.25, 0.5, 0.75, 0.95)  # 分析的分位数

qvar_results <- list()

for (tau in tau_values) {
  cat_to_log(sprintf("  估计分位数 τ = %.2f", tau), log_file)
  
  result <- bayesian_nuclear_norm_qvar(
    Y = Y,
    tau = tau,
    p = VAR_LAGS,
    n_mcmc = MCMC_ITERATIONS,
    n_burn = BURN_IN,
    n_chains = MCMC_CHAINS,
    parallel = TRUE
  )
  
  qvar_results[[as.character(tau)]] <- result
  
  # 保存中间结果
  saveRDS(result, sprintf("results/qvar_tau%.2f_%s.rds", 
                          tau, format(Sys.time(), "%Y%m%d_%H%M")))
}

# 步骤3: MCMC收敛性诊断
# ----------------------------------------------------------------------------
cat_to_log("\n步骤3: MCMC收敛性诊断", log_file)

diagnostics <- list()
for (tau in tau_values) {
  diagnostics[[as.character(tau)]] <- diagnose_mcmc_convergence(
    qvar_results[[as.character(tau)]]
  )
}

# 生成诊断报告
generate_diagnostic_report(diagnostics, "reports/mcmc_diagnostics.html")

# 步骤4: 计算连通性度量
# ----------------------------------------------------------------------------
cat_to_log("\n步骤4: 计算连通性度量", log_file)

H <- FORECAST_HORIZON
connectivity_results <- list()

for (tau in tau_values) {
  cat_to_log(sprintf("  计算分位数 τ = %.2f 的连通性", tau), log_file)
  
  model_result <- qvar_results[[as.character(tau)]]
  
  # 三种冲击类型的连通性
  conn_types <- c("idiosyncratic", "common", "combined")
  conn_results <- list()
  
  for (conn_type in conn_types) {
    conn <- calculate_scenario_connectedness(
      model_result = model_result,
      shock_type = conn_type,
      H = H,
      scenario_type = "fixed"  # 固定分位数场景
    )
    
    conn_results[[conn_type]] <- conn
  }
  
  connectivity_results[[as.character(tau)]] <- conn_results
  
  # 保存连通性结果
  saveRDS(conn_results, 
          sprintf("results/connectivity_tau%.2f.rds", tau))
}

# 步骤5: 动态滚动窗口分析
# ----------------------------------------------------------------------------
cat_to_log("\n步骤5: 动态滚动窗口分析", log_file)

if (DO_ROLLING_ANALYSIS) {
  rolling_results <- rolling_window_analysis(
    Y = Y,
    dates = dates,
    window_size = WINDOW_SIZE,
    step_size = STEP_SIZE,
    tau_sequence = tau_values,
    shock_types = c("idiosyncratic", "common", "combined"),
    parallel = TRUE,
    n_cores = PARALLEL_CORES
  )
  
  saveRDS(rolling_results, "results/rolling_window_results.rds")
  
  # 生成动态分析报告
  generate_dynamic_report(rolling_results, "reports/dynamic_analysis.html")
}

# 步骤6: 场景依赖分析
# ----------------------------------------------------------------------------
cat_to_log("\n步骤6: 场景依赖分析", log_file)

if (DO_SCENARIO_ANALYSIS) {
  # 定义危机场景（如2020年3月COVID冲击）
  crisis_dates <- as.Date(c("2020-03-01", "2020-03-31"))
  crisis_period <- which(dates >= crisis_dates[1] & dates <= crisis_dates[2])
  
  if (length(crisis_period) > 0) {
    # 构建危机场景的分位数路径
    crisis_scenario <- construct_crisis_scenario(
      Y = Y,
      dates = dates,
      crisis_start = crisis_dates[1],
      crisis_end = crisis_dates[2],
      H = H
    )
    
    # 计算危机场景下的连通性
    crisis_connectivity <- scenario_dependent_analysis(
      qvar_results = qvar_results,
      scenario_path = crisis_scenario,
      H = H,
      baseline_tau = 0.5  # 基准为中性分位数
    )
    
    saveRDS(crisis_connectivity, "results/crisis_scenario_results.rds")
    
    # 生成场景分析报告
    generate_scenario_report(crisis_connectivity, 
                             "reports/scenario_analysis.html")
  }
}

# 步骤7: 结果汇总与报告生成
# ----------------------------------------------------------------------------
cat_to_log("\n步骤7: 生成最终报告", log_file)

# 生成综合报告
generate_comprehensive_report(
  qvar_results = qvar_results,
  connectivity_results = connectivity_results,
  rolling_results = if(exists("rolling_results")) rolling_results else NULL,
  scenario_results = if(exists("crisis_connectivity")) crisis_connectivity else NULL,
  asset_names = asset_names,
  dates = dates,
  output_dir = "reports"
)

# 生成学术论文格式的结果表格
generate_academic_tables(
  connectivity_results,
  asset_names,
  "tables/academic_tables.tex"
)

# 步骤8: 敏感性分析
# ----------------------------------------------------------------------------
cat_to_log("\n步骤8: 敏感性分析", log_file)

if (DO_SENSITIVITY_ANALYSIS) {
  sensitivity_results <- sensitivity_analysis(
    Y = Y,
    tau = 0.95,
    parameter_grid = list(
      kappa_prior = list(
        weak = c(0.5, 0.1),
        moderate = c(1, 0.1),
        strong = c(2, 0.1)
      ),
      var_lags = c(1, 2, 3),
      forecast_horizon = c(5, 10, 20)
    )
  )
  
  saveRDS(sensitivity_results, "results/sensitivity_analysis.rds")
  generate_sensitivity_report(sensitivity_results, 
                              "reports/sensitivity_analysis.html")
}

cat_to_log("\n" + strrep("=", 60), log_file)
cat_to_log("🎉 Ando (2024) 精确复现分析完成！", log_file)
cat_to_log(strrep("=", 60), log_file)

# 关闭日志
close_logging(log_file)