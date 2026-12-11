# 概念板块异常注意力冲击、波动率溢出与尾部风险实证研究

**Abnormal Investor Attention, Conditional Volatility Spillovers, and Tail Risk Polarization: Evidence from Twelve Chinese Sector ETFs**

- **在线交互式研究报告（GitHub Pages）**：https://kydddddddddddddd.github.io/etf-attention-study/
- **直接报告路径**：`report/etf-attention-volatility-tail-risk-study.html`

---

## 一、研究概述

本研究基于 Google Cloud BigQuery 维基百科多语言词条日频浏览日志与中国市场 12 只高流动性行业及主题 ETF 的前复权日频交易数据，构建 2024 年 4 月 8 日至 2026 年 12 月 11 日共 `N = 7,824` 条有效观测（12 板块 × 652 交易日）的平衡面板，将样本均衡划分为：

- **科技概念组（Tech Thematic，6 个）**：人工智能（`515980`）、半导体（`512480`）、恒生科技（`513180`）、新能源车（`515030`）、光伏（`515790`）、军工（`512660`）
- **传统防守组（Traditional Defensive，6 个）**：银行（`512800`）、白酒（`512690`）、医药（`512010`）、红利（`510880`）、煤炭（`515220`）、黄金（`518880`）

以沪深 300 ETF（`510300`）为基准构造超额对数收益，依次完成单板块分位数回归全景、含板块固定效应的面板分位数交互检验、ARMA(1,0)-GARCH(1,1)-X（Student-*t*）条件波动率溢出检验，以及 70%/30% 样本外 10% VaR 尾部风险回测。

---

## 二、仓库目录结构

```text
etf-attention-study/
├── index.html                                           # GitHub Pages 根入口自动跳转页
├── README.md                                            # 项目说明文档
├── .gitignore                                           # 敏感凭据与临时文件忽略规则
├── data/
│   ├── attention_raw.csv                                # BigQuery 导出的 12 板块维基百科原始日频浏览量
│   ├── etf_prices.csv                                   # 12 板块 ETF 与沪深 300 前复权日频行情（8,544 行）
│   └── final_panel.csv                                  # 剔除 60 日预热期后的最终平衡面板（7,824 行，零缺失）
├── scripts/
│   ├── build_panel.py                                   # 行情拉取、非交易日折叠与 60 日滚动异常注意力构造
│   └── run_analysis.R                                   # 分位数回归、GARCH(1,1)-X 与样本外 10% VaR 回测脚本
└── report/
    ├── analysis_summary.txt                             # R 统计建模完整输出日志
    └── etf-attention-volatility-tail-risk-study.html    # 自包含交互式数字学术期刊研究报告
```

---

## 三、本地复现步骤

### 1. 数据清洗与平衡面板构建（Python）

```bash
pip install akshare pandas numpy
python scripts/build_panel.py
```

该脚本读取 `data/attention_raw.csv`，通过前复权行情接口获取 13 只 ETF 日线数据，执行非交易日前向折叠与严格滞后 60 交易日滚动基准计算，输出 `data/etf_prices.csv` 与 `data/final_panel.csv`。

### 2. 计量建模与样本外回测（R）

```bash
Rscript scripts/run_analysis.R
```

依赖 R 包：`dplyr`、`quantreg`、`rugarch`。脚本对 `data/final_panel.csv` 按板块实施 1%/99% 缩尾，运行全部四组实证模块并将完整结果写入 `report/analysis_summary.txt`。

### 3. 查看交互式网页报告

直接在浏览器中打开本地 `report/etf-attention-volatility-tail-risk-study.html`，或访问线上 GitHub Pages 页面。
