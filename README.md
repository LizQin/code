# Ando (2024) 精确复现代码库

## 📖 项目简介

本代码库实现了 Ando et al. (2024) 论文《Scenario-based quantile connectedness of the U.S. interbank liquidity risk network》的完整复现。

论文链接：Journal of Econometrics 244 (2024) 105786

## 🏗️ 项目结构

```
ando2024_complete/
├── 01_main_analysis.R              # 主分析脚本
├── 02_bayesian_qvar.R              # 贝叶斯核范数QVAR实现
├── 03_connectedness_metrics.R      # 连通性度量计算
├── 04_visualization_diagnostics.R  # 可视化和诊断
├── 05_scenario_analysis.R          # 场景依赖分析
├── config/
│   ├── project_config.R            # 项目配置
│   └── helpers.R                   # 辅助函数
├── src/                            # 源码目录（C++加速代码）
└── tests/                          # 测试目录
```

## 🚀 快速开始

### 1. 安装依赖

代码会自动检查和安装所需的R包。主要依赖包括：
- MASS, mvtnorm, GIGrvg
- Matrix, coda
- ggplot2, plotly, bayesplot
- 其他工具包

### 2. 配置数据路径

编辑 `config/project_config.R`，设置您的数据文件路径：

```r
DATA_FILE <- "data/liquidity_data.csv"  # 修改为实际路径
```

### 3. 运行分析

```r
source("01_main_analysis.R")
```

## 📚 主要功能

### 核心实现

1. **贝叶斯核范数分位数VAR模型**
   - 完整Gibbs采样实现
   - 支持多链并行
   - 核范数正则化

2. **场景依赖连通性分析**
   - 固定分位数场景
   - 自定义场景路径
   - 历史危机场景构建

3. **冲击分解**
   - 特异冲击（Idiosyncratic shocks）
   - 共同冲击（Common shocks）
   - 组合冲击（Combined shocks）

4. **诊断和可视化**
   - MCMC收敛诊断
   - 网络可视化
   - 动态分析图表

## 📝 使用说明

详细使用说明请参考：
- `README_CODE_COMPLETION.md` - 代码补全说明
- `GITHUB_UPLOAD_GUIDE.md` - GitHub上传指南

## ⚙️ 配置选项

在 `config/project_config.R` 中可以配置：

- MCMC迭代次数和预烧期
- VAR滞后阶数
- 预测步长
- 并行计算设置
- 输出目录

## 🔬 方法学

本实现基于：
- Ando et al. (2024) 的方法论
- 核范数正则化技术
- 贝叶斯MCMC采样
- 广义方差分解

## 📄 许可证

请根据您的需求添加许可证信息。

## 👥 贡献

欢迎提交Issue和Pull Request！

## 📧 联系方式

如有问题，请提交Issue或联系维护者。

---

**版本**: 1.0  
**最后更新**: 2024年  
**状态**: ✅ 核心功能完整，可开始使用

# code
# code
# code
