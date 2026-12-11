r"""Build V2.0 ETF daily prices and aligned attention panel (12 sectors + CSI300 benchmark).

Part 1 of V2.0 upgrade:
1. Fetch 2024-01-01 to latest trading day qfq daily prices for 13 ETFs via Tencent
   interface (`ak.stock_zh_a_hist_tx(..., adjust="qfq")`).
2. Compute `log_ret`, `mkt_log_ret` (510300), and `excess_ret`, and save to
   `data/etf_prices_v2.csv` (UTF-8 without BOM).
3. Read `data/attention_raw_v2.csv` and align with trading days using the exact
   BigQuery Stage 3 logic:
   - Aggregate by `(date, concept, sector_group)` to `total_views`, `zh_views`, `en_views`.
   - Map non-trading days (weekends/holidays) forward to the immediately following
     trading day within a 14-day window; compute per-day averages (`folded_avg_views`,
     `zh_avg_views`, `en_avg_views`) and `days_folded` to eliminate Monday bias.
   - Compute `ln_views = ln(folded_avg_views + 1)`, `ln_zh_views = ln(zh_avg_views + 1)`,
     `ln_amount = ln(amount + 1)`, and subtract each series' strictly-prior 60-trading-day
     rolling mean (`shift(1).rolling(60, min_periods=60).mean()`) to obtain
     `abn_attention`, `abn_zh_attention`, and `abn_amount`.
   - Drop the 60-trading-day warmup period and save to `data/final_panel_v2.csv`
     (UTF-8 without BOM), verifying zero missing core fields across all 12 sectors.
"""

from __future__ import annotations

import datetime as dt
import time
from pathlib import Path

import akshare as ak
import numpy as np
import pandas as pd


START_DATE = "20240101"
END_DATE = dt.date.today().strftime("%Y%m%d")

# 12 thematic & defensive ETFs: code -> (concept, sector_group)
SECTOR_ETFS: dict[str, tuple[str, str]] = {
    # Tech_Thematic (6)
    "515980": ("AI", "Tech_Thematic"),
    "512480": ("Semiconductor", "Tech_Thematic"),
    "513180": ("Tech", "Tech_Thematic"),
    "515030": ("NEV", "Tech_Thematic"),
    "515790": ("Photovoltaic", "Tech_Thematic"),
    "512660": ("Defense", "Tech_Thematic"),
    # Traditional_Defensive (6)
    "512800": ("Bank", "Traditional_Defensive"),
    "512690": ("Liquor", "Traditional_Defensive"),
    "512010": ("Pharma", "Traditional_Defensive"),
    "510880": ("Dividend", "Traditional_Defensive"),
    "515220": ("Coal", "Traditional_Defensive"),
    "518880": ("Gold", "Traditional_Defensive"),
}
BENCHMARK_CODE = "510300"

PROJECT_ROOT = Path(__file__).resolve().parent.parent
DATA_DIR = PROJECT_ROOT / "data"
ATTN_RAW_PATH = DATA_DIR / "attention_raw.csv"
PRICES_OUT_PATH = DATA_DIR / "etf_prices.csv"
PANEL_OUT_PATH = DATA_DIR / "final_panel.csv"

PRICES_COLUMNS = [
    "date",
    "etf_code",
    "concept",
    "sector_group",
    "close",
    "pct_chg",
    "log_ret",
    "mkt_log_ret",
    "excess_ret",
    "turnover_rate",
    "amount",
]

PANEL_COLUMNS = [
    "date",
    "etf_code",
    "concept",
    "sector_group",
    "close",
    "pct_chg",
    "log_ret",
    "mkt_log_ret",
    "excess_ret",
    "amount",
    "days_folded",
    "folded_avg_views",
    "zh_avg_views",
    "en_avg_views",
    "abn_attention",
    "abn_zh_attention",
    "abn_amount",
]


def _normalize_tx_df(df: pd.DataFrame) -> pd.DataFrame:
    """Normalize columns from ak.stock_zh_a_hist_tx (qfq)."""
    out = df.copy()
    if "date" not in out.columns or "close" not in out.columns:
        raise ValueError(f"Unexpected columns from stock_zh_a_hist_tx: {list(df.columns)}")

    out["date"] = pd.to_datetime(out["date"]).dt.strftime("%Y-%m-%d")
    out = out.sort_values("date").drop_duplicates(subset=["date"], keep="last").reset_index(drop=True)

    out["close"] = pd.to_numeric(out["close"], errors="coerce")
    out["pct_chg"] = out["close"].pct_change() * 100.0
    out["turnover_rate"] = np.nan
    out["amount"] = pd.to_numeric(out["amount"], errors="coerce") if "amount" in out.columns else np.nan
    return out[["date", "close", "pct_chg", "turnover_rate", "amount"]]


def fetch_etf_tx(code: str, start_date: str = START_DATE, end_date: str = END_DATE) -> pd.DataFrame:
    """Fetch daily qfq data for a single ETF via Tencent interface with retries."""
    prefix = "sh" if code.startswith(("5", "6")) else "sz"
    symbol = f"{prefix}{code}"
    backoff_seconds = [2.0, 5.0, 10.0, 15.0]
    last_err: Exception | None = None

    for attempt, wait_s in enumerate(backoff_seconds, start=1):
        try:
            raw = ak.stock_zh_a_hist_tx(
                symbol=symbol,
                start_date=start_date,
                end_date=end_date,
                adjust="qfq",
            )
            if raw is not None and not raw.empty:
                df = _normalize_tx_df(raw)
                print(
                    f"[{code}] Fetched {len(df)} rows via stock_zh_a_hist_tx (qfq) "
                    f"[{df['date'].min()} ~ {df['date'].max()}] (attempt {attempt})."
                )
                return df
            last_err = RuntimeError("Empty DataFrame returned by stock_zh_a_hist_tx")
        except Exception as exc:
            last_err = exc
            print(f"[{code}] stock_zh_a_hist_tx attempt {attempt} failed: {exc}")
            if attempt < len(backoff_seconds):
                time.sleep(wait_s)

    raise RuntimeError(f"Failed to fetch ETF {code} ({symbol}) via stock_zh_a_hist_tx: {last_err}")


def fetch_all_prices() -> pd.DataFrame:
    """Fetch benchmark + 12 sector ETFs and compute log_ret & excess_ret."""
    print(f"=== Step 1: Fetching 13 ETFs ({START_DATE} ~ {END_DATE}) via stock_zh_a_hist_tx (qfq) ===")

    # 1. Benchmark (510300)
    mkt_df = fetch_etf_tx(BENCHMARK_CODE)
    mkt_df["mkt_log_ret"] = np.log(mkt_df["close"] / mkt_df["close"].shift(1))
    mkt_ret = mkt_df[["date", "mkt_log_ret"]].copy()
    time.sleep(1.5)

    # 2. 12 Sector ETFs
    frames: list[pd.DataFrame] = []
    for code, (concept, sector_group) in SECTOR_ETFS.items():
        df = fetch_etf_tx(code)
        df["etf_code"] = code
        df["concept"] = concept
        df["sector_group"] = sector_group
        df["log_ret"] = np.log(df["close"] / df["close"].shift(1))
        df = df.merge(mkt_ret, on="date", how="left")
        df["excess_ret"] = df["log_ret"] - df["mkt_log_ret"]
        # Drop first trading day where log_ret is NaN
        df = df.dropna(subset=["log_ret"]).copy()
        frames.append(df[PRICES_COLUMNS])
        time.sleep(1.5)

    prices = pd.concat(frames, ignore_index=True)
    prices = prices.sort_values(["date", "concept"]).reset_index(drop=True)

    DATA_DIR.mkdir(parents=True, exist_ok=True)
    prices.to_csv(PRICES_OUT_PATH, index=False, encoding="utf-8")
    print(f"\nSaved {len(prices)} rows to {PRICES_OUT_PATH} (UTF-8 without BOM).")
    return prices


def build_aligned_panel(prices: pd.DataFrame) -> pd.DataFrame:
    """Align daily Wikipedia attention to trading days and compute 60-day abnormal metrics."""
    print("\n=== Step 2: Cleaning & Aligning Attention Data (BigQuery Stage 3 Logic) ===")
    if not ATTN_RAW_PATH.exists():
        raise FileNotFoundError(f"Attention raw file not found: {ATTN_RAW_PATH}")

    attn_raw = pd.read_csv(ATTN_RAW_PATH, encoding="utf-8")
    required_attn_cols = {"date", "concept", "sector_group", "wiki_lang", "daily_views"}
    missing_cols = required_attn_cols - set(attn_raw.columns)
    if missing_cols:
        raise ValueError(f"Missing columns in {ATTN_RAW_PATH}: {missing_cols}")

    attn_raw["daily_views"] = pd.to_numeric(attn_raw["daily_views"], errors="coerce").fillna(0.0)
    attn_raw["zh_views"] = np.where(attn_raw["wiki_lang"] == "zh", attn_raw["daily_views"], 0.0)
    attn_raw["en_views"] = np.where(attn_raw["wiki_lang"] == "en", attn_raw["daily_views"], 0.0)

    # 1. Aggregate by (date, concept, sector_group)
    attn_daily = (
        attn_raw.groupby(["date", "concept", "sector_group"], as_index=False)
        .agg(
            total_views=("daily_views", "sum"),
            zh_views=("zh_views", "sum"),
            en_views=("en_views", "sum"),
        )
    )
    attn_daily["attn_dt"] = pd.to_datetime(attn_daily["date"])

    # 2. Prepare trading calendar per concept and map non-trading days forward within 14-day window
    prices_work = prices.copy()
    prices_work["trade_dt"] = pd.to_datetime(prices_work["date"])

    panel_frames: list[pd.DataFrame] = []
    expected_concepts = sorted(c for c, _ in SECTOR_ETFS.values())

    for concept in expected_concepts:
        p_sub = (
            prices_work[prices_work["concept"] == concept]
            .sort_values("trade_dt")
            .reset_index(drop=True)
        )
        a_sub = (
            attn_daily[attn_daily["concept"] == concept]
            .sort_values("attn_dt")
            .reset_index(drop=True)
        )
        if p_sub.empty:
            raise RuntimeError(f"No price rows found for concept: {concept}")
        if a_sub.empty:
            raise RuntimeError(f"No attention rows found for concept: {concept}")

        # Forward asof merge: each attn_dt maps to the smallest trade_dt >= attn_dt within 14 days
        trade_cal = p_sub[["trade_dt"]].drop_duplicates().sort_values("trade_dt")
        mapped = pd.merge_asof(
            a_sub,
            trade_cal,
            left_on="attn_dt",
            right_on="trade_dt",
            direction="forward",
            tolerance=pd.Timedelta(days=14),
        )
        mapped = mapped.dropna(subset=["trade_dt"]).copy()

        # Fold by trading day: average daily views eliminates Monday/holiday accumulation bias
        folded = (
            mapped.groupby("trade_dt", as_index=False)
            .agg(
                days_folded=("attn_dt", "count"),
                folded_avg_views=("total_views", "mean"),
                zh_avg_views=("zh_views", "mean"),
                en_avg_views=("en_views", "mean"),
            )
            .sort_values("trade_dt")
            .reset_index(drop=True)
        )

        # Merge onto trading prices
        merged = p_sub.merge(folded, on="trade_dt", how="inner").sort_values("trade_dt").reset_index(drop=True)

        # 3. Compute log-transformed series and strictly-prior 60-trading-day rolling baseline
        ln_views = np.log(merged["folded_avg_views"] + 1.0)
        ln_zh_views = np.log(merged["zh_avg_views"] + 1.0)
        ln_amount = np.log(merged["amount"] + 1.0)

        base_views = ln_views.shift(1).rolling(window=60, min_periods=60).mean()
        base_zh_views = ln_zh_views.shift(1).rolling(window=60, min_periods=60).mean()
        base_amount = ln_amount.shift(1).rolling(window=60, min_periods=60).mean()

        merged["abn_attention"] = (ln_views - base_views).round(6)
        merged["abn_zh_attention"] = (ln_zh_views - base_zh_views).round(6)
        merged["abn_amount"] = (ln_amount - base_amount).round(6)
        merged["folded_avg_views"] = merged["folded_avg_views"].round(2)
        merged["zh_avg_views"] = merged["zh_avg_views"].round(2)
        merged["en_avg_views"] = merged["en_avg_views"].round(2)

        # 4. Drop 60-day warmup period
        merged = merged.iloc[60:].copy()
        panel_frames.append(merged[PANEL_COLUMNS])

    final_panel = pd.concat(panel_frames, ignore_index=True)
    final_panel = final_panel.sort_values(["concept", "date"]).reset_index(drop=True)

    final_panel.to_csv(PANEL_OUT_PATH, index=False, encoding="utf-8")
    print(f"Saved {len(final_panel)} rows to {PANEL_OUT_PATH} (UTF-8 without BOM).")
    return final_panel


def validate_outputs(prices: pd.DataFrame, panel: pd.DataFrame) -> None:
    """Print diagnostics and assert zero missing core fields across all 12 sectors."""
    print("\n=== Step 3: Validation Summary ===")
    core_cols = [
        "date",
        "etf_code",
        "concept",
        "sector_group",
        "close",
        "log_ret",
        "mkt_log_ret",
        "excess_ret",
        "amount",
        "days_folded",
        "folded_avg_views",
        "zh_avg_views",
        "en_avg_views",
        "abn_attention",
        "abn_zh_attention",
        "abn_amount",
    ]
    na_core = panel[core_cols].isna().sum()
    print("Core column NA counts in final_panel_v2.csv:")
    print(na_core.to_string())

    if na_core.sum() > 0:
        raise RuntimeError(f"Found missing values in core columns of final_panel_v2.csv:\n{na_core[na_core > 0]}")

    n_concepts = panel["concept"].nunique()
    if n_concepts != 12:
        raise RuntimeError(f"Expected 12 concepts in final_panel_v2.csv, got {n_concepts}")

    print("\nPer-sector panel summary:")
    for (grp_name, concept), sub in panel.groupby(["sector_group", "concept"], sort=True):
        code = sub["etf_code"].iloc[0]
        print(
            f"  {grp_name:22s} | {concept:14s} ({code}) | rows={len(sub):4d} | "
            f"{sub['date'].min()} ~ {sub['date'].max()} | "
            f"abn_attn mean={sub['abn_attention'].mean():+.4f}, sd={sub['abn_attention'].std():.4f}"
        )

    print(f"\nTotal prices rows: {len(prices)} | Total final panel rows: {len(panel)}")


def main() -> None:
    prices = fetch_all_prices()
    panel = build_aligned_panel(prices)
    validate_outputs(prices, panel)


if __name__ == "__main__":
    main()
