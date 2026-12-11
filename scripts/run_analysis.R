#!/usr/bin/env Rscript
# ==============================================================================
# ETF Concept Attention Shock & Tail Risk Empirical Analysis (V2.0)
# 12 Sectors: Tech_Thematic (6) vs Traditional_Defensive (6)
# Modules:
#   A. 12-Sector Full-Sample Quantile Regression Panorama (CAR_5 & CAR_10, tau=0.1/0.5/0.9)
#   B. Tech_Thematic vs Traditional_Defensive Panel Quantile Regression with Sector FE
#   C. GARCH(1,1)-X Conditional Volatility Model (Student-t, ARMA(1,0), vxreg = lag_abn_attention)
#   D. Out-of-Sample 10% VaR Tail Risk Backtest (70/30 split, Pinball Loss & Kupiec LR_uc)
# ==============================================================================

options(width = 160, scipen = 999)

# ------------------------------------------------------------------------------
# 0. Package Check & Auto-Install rugarch (Tsinghua CRAN binary)
# ------------------------------------------------------------------------------
if (!requireNamespace("rugarch", quietly = TRUE)) {
  cat("Installing rugarch from Tsinghua CRAN mirror (Windows binary)...\n")
  install.packages(
    "rugarch",
    repos = "https://mirrors.tuna.tsinghua.edu.cn/CRAN/",
    type  = "binary"
  )
}

required_pkgs <- c("dplyr", "quantreg", "rugarch")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Missing required R packages: ", paste(missing_pkgs, collapse = ", "))
}

suppressPackageStartupMessages({
  library(dplyr)
  library(quantreg)
  library(rugarch)
})

# ------------------------------------------------------------------------------
# Paths & Output Capture
# ------------------------------------------------------------------------------
input_path  <- "K:/AI/etf-attention-study/data/final_panel.csv"
report_dir  <- "K:/AI/etf-attention-study/report"
output_path <- file.path(report_dir, "analysis_summary.txt")

if (!file.exists(input_path)) {
  stop("Input file not found: ", input_path)
}
dir.create(report_dir, recursive = TRUE, showWarnings = FALSE)

# Capture all detailed output to analysis_summary_v2.txt (UTF-8)
out_con <- file(output_path, open = "wt", encoding = "UTF-8")
sink(out_con, split = FALSE)
on.exit({
  while (sink.number() > 0) sink()
  close(out_con)
}, add = TRUE)

# ------------------------------------------------------------------------------
# Helper Functions
# ------------------------------------------------------------------------------
winsorize_vec <- function(x, probs = c(0.01, 0.99)) {
  qs <- stats::quantile(x, probs = probs, na.rm = TRUE, names = FALSE)
  pmin(pmax(x, qs[1]), qs[2])
}

sig_stars <- function(p) {
  if (is.na(p)) return("")
  if (p < 0.01) return("***")
  if (p < 0.05) return("**")
  if (p < 0.10) return("*")
  ""
}

fmt_coef_sig <- function(est, p, digits = 4) {
  if (is.na(est)) return("NA")
  paste0(formatC(est, format = "f", digits = digits), sig_stars(p))
}

fmt_p <- function(p) {
  if (is.na(p)) return("NA")
  paste0(formatC(p, format = "f", digits = 4), sig_stars(p))
}

safe_rq_summary <- function(fml, tau, data_df) {
  rq_fit <- suppressWarnings(quantreg::rq(fml, tau = tau, data = data_df))
  rq_sum <- tryCatch(
    suppressWarnings(summary(rq_fit, se = "nid")),
    error = function(e) {
      set.seed(42)
      suppressWarnings(summary(rq_fit, se = "boot", R = 500))
    }
  )
  coef_mat <- rq_sum$coefficients
  # Fallback to bootstrap if any p-value or SE is NA/NaN
  if (any(is.na(coef_mat[, 2])) || any(is.na(coef_mat[, 4]))) {
    set.seed(42)
    rq_sum <- suppressWarnings(summary(rq_fit, se = "boot", R = 500))
    coef_mat <- rq_sum$coefficients
  }
  list(fit = rq_fit, coef = coef_mat, n = length(rq_fit$residuals))
}

pinball_loss <- function(y, q_hat, tau = 0.10) {
  u <- y - q_hat
  mean(ifelse(u >= 0, tau * u, (tau - 1.0) * u), na.rm = TRUE)
}

kupiec_uc_test <- function(y, q_hat, tau = 0.10) {
  valid <- !is.na(y) & !is.na(q_hat)
  y_v <- y[valid]
  q_v <- q_hat[valid]
  T_n <- length(y_v)
  x_n <- sum(y_v < q_v)
  p_hat <- x_n / T_n

  # Log-likelihood under H0 (p = tau)
  ll0 <- (T_n - x_n) * log(1 - tau) + x_n * log(tau)
  # Log-likelihood under H1 (p = p_hat)
  ll1 <- 0
  if (x_n > 0)       ll1 <- ll1 + x_n * log(p_hat)
  if (T_n - x_n > 0) ll1 <- ll1 + (T_n - x_n) * log(1 - p_hat)

  lr_uc <- max(0, -2 * (ll0 - ll1))
  p_val <- stats::pchisq(lr_uc, df = 1, lower.tail = FALSE)
  list(T_n = T_n, exceedances = x_n, exceed_rate = p_hat, LR_uc = lr_uc, p_val = p_val)
}

# ------------------------------------------------------------------------------
# 1. Load Data, Per-Sector 1%/99% Winsorization, Lead/Lag Variables
# ------------------------------------------------------------------------------
cat("================================================================================\n")
cat("  ETF 概念板块异常注意力冲击与尾部风险实证研究 V2.0 —— 完整统计建模报告\n")
cat("================================================================================\n")
cat("生成时间: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n", sep = "")
cat("数据路径: ", input_path, "\n", sep = "")
cat("输出路径: ", output_path, "\n", sep = "")
cat("R 版本  : ", R.version.string, " | rugarch ", as.character(packageVersion("rugarch")), "\n\n", sep = "")

raw_df <- utils::read.csv(input_path, stringsAsFactors = FALSE)
raw_df$date <- as.Date(raw_df$date)

tech_concepts <- c("AI", "Semiconductor", "Tech", "NEV", "Photovoltaic", "Defense")
def_concepts  <- c("Bank", "Liquor", "Pharma", "Dividend", "Coal", "Gold")
all_concepts  <- c(tech_concepts, def_concepts)

panel_df <- raw_df %>%
  dplyr::arrange(concept, date) %>%
  dplyr::group_by(concept) %>%
  dplyr::mutate(
    excess_ret       = winsorize_vec(excess_ret,       probs = c(0.01, 0.99)),
    abn_attention    = winsorize_vec(abn_attention,    probs = c(0.01, 0.99)),
    abn_zh_attention = winsorize_vec(abn_zh_attention, probs = c(0.01, 0.99)),
    abn_amount       = winsorize_vec(abn_amount,       probs = c(0.01, 0.99)),
    lag_excess_ret    = dplyr::lag(excess_ret, 1),
    lag_abn_attention = dplyr::lag(abn_attention, 1),
    CAR_1  = dplyr::lead(excess_ret, 1),
    CAR_5  = dplyr::lead(excess_ret, 1) + dplyr::lead(excess_ret, 2) +
             dplyr::lead(excess_ret, 3) + dplyr::lead(excess_ret, 4) +
             dplyr::lead(excess_ret, 5),
    CAR_10 = dplyr::lead(excess_ret, 1) + dplyr::lead(excess_ret, 2) +
             dplyr::lead(excess_ret, 3) + dplyr::lead(excess_ret, 4) +
             dplyr::lead(excess_ret, 5) + dplyr::lead(excess_ret, 6) +
             dplyr::lead(excess_ret, 7) + dplyr::lead(excess_ret, 8) +
             dplyr::lead(excess_ret, 9) + dplyr::lead(excess_ret, 10)
  ) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(
    is_tech = ifelse(sector_group == "Tech_Thematic", 1L, 0L),
    concept = factor(concept, levels = all_concepts)
  )

cat("--- [数据概览与 1%/99% 分板块缩尾检查] ---\n")
cat(sprintf("总样本行数: %d | 板块数: %d | 日期范围: %s 至 %s\n",
            nrow(panel_df), length(unique(panel_df$concept)),
            as.character(min(panel_df$date)), as.character(max(panel_df$date))))
cat("Tech_Thematic (6)        : ", paste(tech_concepts, collapse = ", "), "\n", sep = "")
cat("Traditional_Defensive (6): ", paste(def_concepts, collapse = ", "), "\n\n", sep = "")

sector_diag <- panel_df %>%
  dplyr::group_by(sector_group, concept) %>%
  dplyr::summarise(
    etf_code       = dplyr::first(etf_code),
    N              = dplyr::n(),
    mean_ex_ret    = mean(excess_ret, na.rm = TRUE),
    sd_ex_ret      = stats::sd(excess_ret, na.rm = TRUE),
    mean_abn_attn  = mean(abn_attention, na.rm = TRUE),
    sd_abn_attn    = stats::sd(abn_attention, na.rm = TRUE),
    .groups = "drop"
  )
print(as.data.frame(sector_diag), row.names = FALSE, digits = 5)
cat("\n")

# ==============================================================================
# MODULE A: 12 板块全样本分位数回归全景 (CAR_5 & CAR_10, tau = 0.1, 0.5, 0.9)
# ==============================================================================
cat("================================================================================\n")
cat("  模块 A: 12 板块全样本分位数回归全景 (CAR_5 & CAR_10, tau = 0.1, 0.5, 0.9)\n")
cat("================================================================================\n")
cat("模型设定: CAR_h ~ abn_attention + mkt_log_ret + lag_excess_ret\n\n")

taus <- c(0.1, 0.5, 0.9)
modA_rows <- list()

for (cpt in all_concepts) {
  sub_df <- panel_df %>% dplyr::filter(concept == cpt)
  grp_name <- as.character(sub_df$sector_group[1])
  for (h in c(5, 10)) {
    fml <- stats::as.formula(paste0("CAR_", h, " ~ abn_attention + mkt_log_ret + lag_excess_ret"))
    for (tv in taus) {
      res <- safe_rq_summary(fml, tau = tv, data_df = sub_df)
      cm  <- res$coef
      modA_rows[[length(modA_rows) + 1L]] <- data.frame(
        sector_group = grp_name,
        concept      = cpt,
        horizon      = paste0("CAR_", h),
        tau          = tv,
        coef         = cm["abn_attention", 1],
        se           = cm["abn_attention", 2],
        t_stat       = cm["abn_attention", 3],
        p_val        = cm["abn_attention", 4],
        sig          = sig_stars(cm["abn_attention", 4]),
        N            = res$n,
        stringsAsFactors = FALSE
      )
    }
  }
}
modA_df <- do.call(rbind, modA_rows)

cat("[A.1] 完整明细表 (12 板块 x 2 窗口 x 3 分位点 = 72 组回归):\n")
print(modA_df, row.names = FALSE, digits = 5)
cat("\n")

# Build compact wide table for CAR_5 and CAR_10
build_modA_wide <- function(h_label) {
  sub <- modA_df %>% dplyr::filter(horizon == h_label)
  out_list <- lapply(all_concepts, function(cpt) {
    s <- sub %>% dplyr::filter(concept == cpt)
    r10 <- s[s$tau == 0.1, ]
    r50 <- s[s$tau == 0.5, ]
    r90 <- s[s$tau == 0.9, ]
    data.frame(
      Group   = ifelse(r10$sector_group == "Tech_Thematic", "Tech", "Def"),
      Concept = cpt,
      Tau_0.1 = fmt_coef_sig(r10$coef, r10$p_val, 4),
      p_0.1   = round(r10$p_val, 4),
      Tau_0.5 = fmt_coef_sig(r50$coef, r50$p_val, 4),
      p_0.5   = round(r50$p_val, 4),
      Tau_0.9 = fmt_coef_sig(r90$coef, r90$p_val, 4),
      p_0.9   = round(r90$p_val, 4),
      Spread_90_10 = round(r90$coef - r10$coef, 4),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, out_list)
}

modA_wide_5  <- build_modA_wide("CAR_5")
modA_wide_10 <- build_modA_wide("CAR_10")

cat("[A.2] CAR_5 分位数回归横向对比汇总 (abn_attention 系数与极化宽度 beta_0.9 - beta_0.1):\n")
print(modA_wide_5, row.names = FALSE)
cat("\n[A.3] CAR_10 分位数回归横向对比汇总 (abn_attention 系数与极化宽度 beta_0.9 - beta_0.1):\n")
print(modA_wide_10, row.names = FALSE)
cat("\n")

# ==============================================================================
# MODULE B: 科技概念 vs 传统防守 —— 含板块固定效应的面板分位数回归
# ==============================================================================
cat("================================================================================\n")
cat("  模块 B: 科技概念 vs 传统防守 —— 含板块固定效应的面板分位数回归\n")
cat("================================================================================\n")
cat("注: 全样本交互回归中 is_tech 主效应被板块固定效应 factor(concept) 完全吸收，\n")
cat("    等价满秩设定为 CAR_h ~ abn_attention + abn_attention:is_tech + mkt_log_ret + factor(concept)。\n\n")

modB_inter_rows <- list()
for (h in c(5, 10)) {
  fml <- stats::as.formula(paste0("CAR_", h, " ~ abn_attention + abn_attention:is_tech + mkt_log_ret + factor(concept)"))
  for (tv in taus) {
    res <- safe_rq_summary(fml, tau = tv, data_df = panel_df)
    cm  <- res$coef
    modB_inter_rows[[length(modB_inter_rows) + 1L]] <- data.frame(
      horizon      = paste0("CAR_", h),
      tau          = tv,
      def_coef     = cm["abn_attention", 1],
      def_se       = cm["abn_attention", 2],
      def_p        = cm["abn_attention", 4],
      def_sig      = sig_stars(cm["abn_attention", 4]),
      inter_coef   = cm["abn_attention:is_tech", 1],
      inter_se     = cm["abn_attention:is_tech", 2],
      inter_t      = cm["abn_attention:is_tech", 3],
      inter_p      = cm["abn_attention:is_tech", 4],
      inter_sig    = sig_stars(cm["abn_attention:is_tech", 4]),
      tech_implied = cm["abn_attention", 1] + cm["abn_attention:is_tech", 1],
      N            = res$n,
      stringsAsFactors = FALSE
    )
  }
}
modB_inter_df <- do.call(rbind, modB_inter_rows)

cat("[B.1] 全样本交互面板分位数回归 (abn_attention = 传统防守基准斜率; abn_attention:is_tech = 科技组差异斜率):\n")
print(modB_inter_df, row.names = FALSE, digits = 5)
cat("\n")

# Subgroup Panel QR with Sector FE
modB_grp_rows <- list()
for (grp_label in c("Tech_Thematic", "Traditional_Defensive")) {
  sub_g <- panel_df %>%
    dplyr::filter(sector_group == grp_label) %>%
    dplyr::mutate(concept = droplevels(concept))
  for (h in c(5, 10)) {
    fml <- stats::as.formula(paste0("CAR_", h, " ~ abn_attention + mkt_log_ret + factor(concept)"))
    for (tv in taus) {
      res <- safe_rq_summary(fml, tau = tv, data_df = sub_g)
      cm  <- res$coef
      modB_grp_rows[[length(modB_grp_rows) + 1L]] <- data.frame(
        sector_group = grp_label,
        horizon      = paste0("CAR_", h),
        tau          = tv,
        coef         = cm["abn_attention", 1],
        se           = cm["abn_attention", 2],
        t_stat       = cm["abn_attention", 3],
        p_val        = cm["abn_attention", 4],
        sig          = sig_stars(cm["abn_attention", 4]),
        N            = res$n,
        stringsAsFactors = FALSE
      )
    }
  }
}
modB_grp_df <- do.call(rbind, modB_grp_rows)

cat("[B.2] 分组面板分位数回归 (CAR_h ~ abn_attention + mkt_log_ret + factor(concept)):\n")
print(modB_grp_df, row.names = FALSE, digits = 5)
cat("\n")

cat("[B.3] 两组左右尾极化强度对比 (Spread = beta_0.9 - beta_0.1):\n")
spread_rows <- list()
for (h_lbl in c("CAR_5", "CAR_10")) {
  for (grp_label in c("Tech_Thematic", "Traditional_Defensive")) {
    s <- modB_grp_df %>% dplyr::filter(horizon == h_lbl, sector_group == grp_label)
    b10 <- s$coef[s$tau == 0.1]; p10 <- s$p_val[s$tau == 0.1]
    b50 <- s$coef[s$tau == 0.5]; p50 <- s$p_val[s$tau == 0.5]
    b90 <- s$coef[s$tau == 0.9]; p90 <- s$p_val[s$tau == 0.9]
    spread_rows[[length(spread_rows) + 1L]] <- data.frame(
      horizon      = h_lbl,
      sector_group = grp_label,
      beta_0.1     = fmt_coef_sig(b10, p10, 4),
      beta_0.5     = fmt_coef_sig(b50, p50, 4),
      beta_0.9     = fmt_coef_sig(b90, p90, 4),
      spread_90_10 = round(b90 - b10, 4),
      stringsAsFactors = FALSE
    )
  }
}
modB_spread_df <- do.call(rbind, spread_rows)
print(modB_spread_df, row.names = FALSE)
cat("\n")

# ==============================================================================
# MODULE C: GARCH(1,1)-X 条件波动率模型 (Student-t, ARMA(1,0), vxreg = lag_abn_attention)
# ==============================================================================
cat("================================================================================\n")
cat("  模块 C: GARCH(1,1)-X 条件波动率模型 (sGARCH(1,1) + ARMA(1,0) + Student-t)\n")
cat("================================================================================\n")
cat("模型设定: 均值方程 ARMA(1,0), 方差方程外生变量 external.regressors = lag_abn_attention,\n")
cat("          残差分布 Student-t (std), 优化器 solver = 'hybrid'。\n")
cat("          为提升极大似然数值稳定性，超额收益率按百分比尺度 (excess_ret * 100) 拟合。\n\n")

modC_rows <- list()

for (cpt in all_concepts) {
  sub_g <- panel_df %>%
    dplyr::filter(concept == cpt, !is.na(excess_ret), !is.na(lag_abn_attention)) %>%
    dplyr::arrange(date)
  grp_name <- as.character(sub_g$sector_group[1])

  y_vec <- sub_g$excess_ret * 100.0
  x_mat <- matrix(sub_g$lag_abn_attention, ncol = 1)
  colnames(x_mat) <- "lag_abn_attention"

  spec <- rugarch::ugarchspec(
    variance.model = list(
      model               = "sGARCH",
      garchOrder          = c(1, 1),
      external.regressors = x_mat
    ),
    mean.model = list(
      armaOrder    = c(1, 0),
      include.mean = TRUE
    ),
    distribution.model = "std"
  )

  fit <- tryCatch(
    rugarch::ugarchfit(spec = spec, data = y_vec, solver = "hybrid"),
    error = function(e) NULL
  )

  if (is.null(fit) || rugarch::convergence(fit) != 0) {
    fit2 <- tryCatch(
      rugarch::ugarchfit(spec = spec, data = y_vec, solver = "solnp"),
      error = function(e) NULL
    )
    if (!is.null(fit2) && rugarch::convergence(fit2) == 0) {
      fit <- fit2
    }
  }

  if (is.null(fit)) {
    modC_rows[[length(modC_rows) + 1L]] <- data.frame(
      sector_group = grp_name, concept = cpt, converged = FALSE,
      vxreg1_est = NA_real_, vxreg1_se = NA_real_, vxreg1_t = NA_real_, vxreg1_p = NA_real_,
      vxreg1_sig = "", alpha1 = NA_real_, beta1 = NA_real_, persistence = NA_real_,
      shape = NA_real_, N = length(y_vec), stringsAsFactors = FALSE
    )
    next
  }

  conv_ok <- (rugarch::convergence(fit) == 0)
  mc <- fit@fit$matcoef
  cf <- rugarch::coef(fit)

  vx_est <- if ("vxreg1" %in% rownames(mc)) mc["vxreg1", 1] else unname(cf["vxreg1"])
  vx_se  <- if ("vxreg1" %in% rownames(mc)) mc["vxreg1", 2] else NA_real_
  vx_t   <- if ("vxreg1" %in% rownames(mc)) mc["vxreg1", 3] else NA_real_
  vx_p   <- if ("vxreg1" %in% rownames(mc)) mc["vxreg1", 4] else NA_real_
  a1     <- unname(cf["alpha1"])
  b1     <- unname(cf["beta1"])
  shp    <- unname(cf["shape"])

  modC_rows[[length(modC_rows) + 1L]] <- data.frame(
    sector_group = grp_name,
    concept      = cpt,
    converged    = conv_ok,
    vxreg1_est   = vx_est,
    vxreg1_se    = vx_se,
    vxreg1_t     = vx_t,
    vxreg1_p     = vx_p,
    vxreg1_sig   = sig_stars(vx_p),
    alpha1       = a1,
    beta1        = b1,
    persistence  = a1 + b1,
    shape        = shp,
    N            = length(y_vec),
    stringsAsFactors = FALSE
  )

  cat(sprintf("--- %s (%s) | N=%d | 收敛=%s ---\n", cpt, grp_name, length(y_vec), ifelse(conv_ok, "是", "否")))
  print(round(mc, 6))
  cat("\n")
}

modC_df <- do.call(rbind, modC_rows)
cat("[C.1] 12 板块 GARCH(1,1)-X 核心参数汇总表:\n")
print(modC_df, row.names = FALSE, digits = 5)
cat("\n")

# ==============================================================================
# MODULE D: 样本外 10% VaR 尾部风险回测 (前 70% 训练 / 后 30% 测试)
# ==============================================================================
cat("================================================================================\n")
cat("  模块 D: 样本外 10% VaR 尾部风险回测 (前 70% 交易日训练 / 后 30% 样本外测试)\n")
cat("================================================================================\n")
cat("基准模型 M0: CAR_5 ~ mkt_log_ret + lag_excess_ret (tau = 0.10)\n")
cat("扩展模型 M1: CAR_5 ~ mkt_log_ret + lag_excess_ret + abn_attention (tau = 0.10)\n\n")

valid_var_df <- panel_df %>%
  dplyr::filter(!is.na(CAR_5), !is.na(mkt_log_ret), !is.na(lag_excess_ret), !is.na(abn_attention))

all_valid_dates <- sort(unique(valid_var_df$date))
split_idx       <- floor(0.70 * length(all_valid_dates))
cutoff_date     <- all_valid_dates[split_idx]
test_start_date <- all_valid_dates[split_idx + 1L]

cat(sprintf("有效交易日总数: %d | 训练集 (70%%): %s 至 %s (%d 天) | 测试集 (30%%): %s 至 %s (%d 天)\n\n",
            length(all_valid_dates),
            as.character(min(all_valid_dates)), as.character(cutoff_date), split_idx,
            as.character(test_start_date), as.character(max(all_valid_dates)),
            length(all_valid_dates) - split_idx))

tau_var <- 0.10
modD_rows <- list()
oos_pred_list <- list()

for (cpt in all_concepts) {
  sub_v <- valid_var_df %>% dplyr::filter(concept == cpt) %>% dplyr::arrange(date)
  grp_name <- as.character(sub_v$sector_group[1])

  train_df <- sub_v %>% dplyr::filter(date <= cutoff_date)
  test_df  <- sub_v %>% dplyr::filter(date >  cutoff_date)

  fit_m0 <- suppressWarnings(quantreg::rq(CAR_5 ~ mkt_log_ret + lag_excess_ret,
                                          tau = tau_var, data = train_df))
  fit_m1 <- suppressWarnings(quantreg::rq(CAR_5 ~ mkt_log_ret + lag_excess_ret + abn_attention,
                                          tau = tau_var, data = train_df))

  pred_m0 <- as.numeric(stats::predict(fit_m0, newdata = test_df))
  pred_m1 <- as.numeric(stats::predict(fit_m1, newdata = test_df))
  y_true  <- test_df$CAR_5

  pl_m0 <- pinball_loss(y_true, pred_m0, tau = tau_var)
  pl_m1 <- pinball_loss(y_true, pred_m1, tau = tau_var)
  improv_pct <- (pl_m0 - pl_m1) / pl_m0 * 100.0

  kp_m0 <- kupiec_uc_test(y_true, pred_m0, tau = tau_var)
  kp_m1 <- kupiec_uc_test(y_true, pred_m1, tau = tau_var)

  modD_rows[[length(modD_rows) + 1L]] <- data.frame(
    sector_group   = grp_name,
    concept        = cpt,
    N_train        = nrow(train_df),
    N_test         = nrow(test_df),
    PL_M0          = pl_m0,
    PL_M1          = pl_m1,
    PL_Improv_Pct  = improv_pct,
    ExcRate_M0     = kp_m0$exceed_rate,
    LR_uc_M0       = kp_m0$LR_uc,
    Kupiec_p_M0    = kp_m0$p_val,
    ExcRate_M1     = kp_m1$exceed_rate,
    LR_uc_M1       = kp_m1$LR_uc,
    Kupiec_p_M1    = kp_m1$p_val,
    stringsAsFactors = FALSE
  )

  oos_pred_list[[cpt]] <- data.frame(
    sector_group = grp_name,
    concept      = cpt,
    date         = test_df$date,
    y_true       = y_true,
    pred_m0      = pred_m0,
    pred_m1      = pred_m1,
    stringsAsFactors = FALSE
  )
}

modD_df  <- do.call(rbind, modD_rows)
oos_all  <- do.call(rbind, oos_pred_list)

# Group-level pooled OOS summaries
grp_summaries <- list()
for (g_lbl in c("Tech_Thematic", "Traditional_Defensive", "ALL_12_SECTORS")) {
  sub_o <- if (g_lbl == "ALL_12_SECTORS") oos_all else oos_all %>% dplyr::filter(sector_group == g_lbl)
  pl0 <- pinball_loss(sub_o$y_true, sub_o$pred_m0, tau = tau_var)
  pl1 <- pinball_loss(sub_o$y_true, sub_o$pred_m1, tau = tau_var)
  imp <- (pl0 - pl1) / pl0 * 100.0
  k0  <- kupiec_uc_test(sub_o$y_true, sub_o$pred_m0, tau = tau_var)
  k1  <- kupiec_uc_test(sub_o$y_true, sub_o$pred_m1, tau = tau_var)

  grp_summaries[[length(grp_summaries) + 1L]] <- data.frame(
    Group          = g_lbl,
    N_OOS          = nrow(sub_o),
    PL_M0          = pl0,
    PL_M1          = pl1,
    PL_Improv_Pct  = imp,
    ExcRate_M0     = k0$exceed_rate,
    LR_uc_M0       = k0$LR_uc,
    Kupiec_p_M0    = k0$p_val,
    ExcRate_M1     = k1$exceed_rate,
    LR_uc_M1       = k1$LR_uc,
    Kupiec_p_M1    = k1$p_val,
    stringsAsFactors = FALSE
  )
}
modD_grp_df <- do.call(rbind, grp_summaries)

cat("[D.1] 12 板块样本外 10% VaR 回测明细表:\n")
print(modD_df, row.names = FALSE, digits = 5)
cat("\n[D.2] 科技概念 vs 传统防守 样本外 10% VaR 汇总对比表:\n")
print(modD_grp_df, row.names = FALSE, digits = 5)
cat("\n")

cat("================================================================================\n")
cat("  完整报告结束 (已保存至 ", output_path, ")\n", sep = "")
cat("================================================================================\n")

# Close sink so the concise Chinese core summary prints cleanly to stdout
while (sink.number() > 0) sink()
close(out_con)
on.exit(NULL)

# ==============================================================================
# CONSOLE OUTPUT: 结构清晰的中文核心结果汇总表
# ==============================================================================
cat("\n")
cat("================================================================================\n")
cat("       ETF 异常注意力与尾部风险 V2.0 实证研究 —— 核心结果中文汇总表\n")
cat("================================================================================\n")
cat(sprintf("样本范围: %s 至 %s | 12 板块总观测数: %d (每板块约 %d 交易日)\n",
            as.character(min(panel_df$date)), as.character(max(panel_df$date)),
            nrow(panel_df), round(nrow(panel_df) / 12)))
cat("完整报告已保存至: ", output_path, "\n\n", sep = "")

cat("【一、模块 A：12 板块分位数回归全景 (abn_attention 系数, CAR_5 & CAR_10)】\n")
cat("  (A1) CAR_5:\n")
print(modA_wide_5, row.names = FALSE)
cat("\n  (A2) CAR_10:\n")
print(modA_wide_10, row.names = FALSE)

cat("\n【二、模块 B：科技概念 vs 传统防守 面板分位数回归 (含板块固定效应)】\n")
cat("  (B1) 全样本交互项检验 (abn_attention:is_tech = 科技组相对传统组的额外斜率):\n")
b1_disp <- modB_inter_df %>%
  dplyr::transmute(
    窗口       = horizon,
    分位点     = tau,
    传统防守组 = mapply(fmt_coef_sig, def_coef, def_p),
    科技差异项 = mapply(fmt_coef_sig, inter_coef, inter_p),
    差异项p值  = round(inter_p, 4),
    科技隐含斜率 = round(tech_implied, 4),
    样本量     = N
  )
print(b1_disp, row.names = FALSE)

cat("\n  (B2) 分组极化强度对比 (Spread = beta_0.9 - beta_0.1):\n")
b2_disp <- modB_spread_df %>%
  dplyr::rename(
    窗口 = horizon, 板块组 = sector_group,
    左尾_0.1 = beta_0.1, 中位_0.5 = beta_0.5, 右尾_0.9 = beta_0.9, 极化宽度 = spread_90_10
  )
print(b2_disp, row.names = FALSE)

cat("\n【三、模块 C：GARCH(1,1)-X 条件波动率模型 (外生变量 = lag_abn_attention)】\n")
c_disp <- modC_df %>%
  dplyr::transmute(
    板块组   = ifelse(sector_group == "Tech_Thematic", "Tech", "Def"),
    板块     = concept,
    收敛     = ifelse(converged, "是", "否"),
    vxreg1   = mapply(fmt_coef_sig, vxreg1_est, vxreg1_p, MoreArgs = list(digits = 5)),
    SE       = round(vxreg1_se, 5),
    p值      = round(vxreg1_p, 4),
    alpha1   = round(alpha1, 4),
    beta1    = round(beta1, 4),
    持续性   = round(persistence, 4),
    t自由度  = round(shape, 2)
  )
print(c_disp, row.names = FALSE)

cat("\n【四、模块 D：样本外 10% VaR 回测 (70% 训练 / 30% 样本外测试)】\n")
cat(sprintf("  训练集: %s ~ %s (%d天) | 测试集: %s ~ %s (%d天)\n",
            as.character(min(all_valid_dates)), as.character(cutoff_date), split_idx,
            as.character(test_start_date), as.character(max(all_valid_dates)),
            length(all_valid_dates) - split_idx))
cat("  (D1) 12 板块回测明细:\n")
d1_disp <- modD_df %>%
  dplyr::transmute(
    组别       = ifelse(sector_group == "Tech_Thematic", "Tech", "Def"),
    板块       = concept,
    PL_M0      = round(PL_M0, 6),
    PL_M1      = round(PL_M1, 6),
    改善比例   = sprintf("%+.2f%%", PL_Improv_Pct),
    M0击穿率   = sprintf("%.2f%%", ExcRate_M0 * 100),
    M0_KupiecP = round(Kupiec_p_M0, 4),
    M1击穿率   = sprintf("%.2f%%", ExcRate_M1 * 100),
    M1_KupiecP = round(Kupiec_p_M1, 4)
  )
print(d1_disp, row.names = FALSE)

cat("\n  (D2) 分组汇总对比:\n")
d2_disp <- modD_grp_df %>%
  dplyr::transmute(
    分组       = Group,
    OOS样本数  = N_OOS,
    PL_M0      = round(PL_M0, 6),
    PL_M1      = round(PL_M1, 6),
    改善比例   = sprintf("%+.2f%%", PL_Improv_Pct),
    M0击穿率   = sprintf("%.2f%%", ExcRate_M0 * 100),
    M0_LRuc    = round(LR_uc_M0, 3),
    M0_p值     = round(Kupiec_p_M0, 4),
    M1击穿率   = sprintf("%.2f%%", ExcRate_M1 * 100),
    M1_LRuc    = round(LR_uc_M1, 3),
    M1_p值     = round(Kupiec_p_M1, 4)
  )
print(d2_disp, row.names = FALSE)
cat("================================================================================\n")
cat("注: 显著性标记 *** p<0.01, ** p<0.05, * p<0.10；Kupiec 检验 p>0.05 表示通过无条件覆盖率检验。\n")
