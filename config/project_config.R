# ============================================================================
# 文件: config/project_config.R
# 功能: 项目配置文件
# ============================================================================

# 数据文件路径
DATA_FILE <- "data/liquidity_data.csv"  # 修改为实际数据路径
DATE_COL <- "date"  # 日期列名
SCALE_DATA <- TRUE  # 是否标准化数据
REMOVE_OUTLIERS <- TRUE  # 是否移除异常值

# MCMC设置
MCMC_ITERATIONS <- 5000  # MCMC迭代次数
BURN_IN <- 1000  # 预烧期
MCMC_CHAINS <- 3  # MCMC链数

# VAR模型设置
VAR_LAGS <- 1  # VAR滞后阶数

# 连通性分析设置
FORECAST_HORIZON <- 12  # 预测步长H

# 滚动窗口分析设置
DO_ROLLING_ANALYSIS <- FALSE  # 是否进行滚动窗口分析
WINDOW_SIZE <- 200  # 滚动窗口大小
STEP_SIZE <- 20  # 滚动步长

# 场景分析设置
DO_SCENARIO_ANALYSIS <- FALSE  # 是否进行场景分析

# 敏感性分析设置
DO_SENSITIVITY_ANALYSIS <- FALSE  # 是否进行敏感性分析

# 并行计算设置
PARALLEL_CORES <- 4  # 并行计算核心数

# 日志设置
LOG_FILE <- "logs/analysis_log.txt"  # 日志文件路径

# 输出目录
RESULTS_DIR <- "results"  # 结果目录
REPORTS_DIR <- "reports"  # 报告目录
TABLES_DIR <- "tables"  # 表格目录

# 创建必要的目录
dir.create(RESULTS_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(REPORTS_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(TABLES_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(dirname(LOG_FILE), showWarnings = FALSE, recursive = TRUE)
if (!is.null(DATA_FILE) && dirname(DATA_FILE) != ".") {
  dir.create(dirname(DATA_FILE), showWarnings = FALSE, recursive = TRUE)
}

