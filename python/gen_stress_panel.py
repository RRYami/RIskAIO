#!/usr/bin/env python3
"""Synthetic stress-panel generator (contract v1, docs/stress-panel-contract.md).

Deterministic (seeded, stdlib-only) stand-in for the database service's real
vintages: ~36 correlated daily series over --days business days, built from a
latent factor model with known ground-truth loadings plus a crash regime
(last --crash-start offset, --crash-len days: equity drawdown, vol spike,
spread widening, rates rally, correlations -> 1). Deliberately nasty edges:
per-series random missing rows, JP/Asia extra holidays, one near-constant
series. Real data swaps in behind the same loader later (agreed plan D3,
synthetic-first).

Layout under --out: series_panel.csv  series_meta.csv  manifest.json
"""

from __future__ import annotations

import argparse
import csv
import hashlib
import json
import math
import random
import sys
from datetime import date, timedelta
from pathlib import Path

PANEL_COLUMNS = ("date", "series_id", "value", "currency", "unit")
META_COLUMNS = (
    "series_id", "name", "family", "currency", "unit", "freq",
    "adjustment", "source", "quote_convention",
)
TENORS = (("3M", 0.25), ("2Y", 2.0), ("5Y", 5.0), ("10Y", 10.0), ("30Y", 30.0))
BLOCS = ("USD", "EUR", "GBP", "JPY")
BASE_YIELDS = {
    "USD": (0.020, 0.025, 0.035, 0.040, 0.042),
    "EUR": (0.005, 0.012, 0.020, 0.025, 0.027),
    "GBP": (0.015, 0.022, 0.032, 0.038, 0.040),
    "JPY": (-0.002, 0.000, 0.002, 0.006, 0.012),
}
INDEX_START = {"SPX": 3800.0, "SXXP": 500.0, "TOPIX": 2100.0, "FTSE": 7500.0, "HSI": 17000.0}
INDEX_BETA = {"SPX": 1.00, "SXXP": 0.85, "TOPIX": 0.80, "FTSE": 0.75, "HSI": 0.90}
INDEX_CCY = {"SPX": "USD", "SXXP": "EUR", "TOPIX": "JPY", "FTSE": "GBP", "HSI": "HKD"}
JP_HOLIDAYS_MD = {(1, 1), (1, 8), (2, 11), (4, 29), (5, 3), (5, 4), (5, 5), (12, 29), (12, 30), (12, 31)}
TARGET2_MD = {(1, 1), (5, 1), (12, 25), (12, 26)}


def business_days(start: date, count: int) -> list[date]:
    out, d = [], start
    while len(out) < count:
        if d.weekday() < 5 and (d.month, d.day) not in TARGET2_MD:
            out.append(d)
        d += timedelta(days=1)
    return out


def fmt(v: float) -> str:
    return f"{v:.8g}"


def sha(p: Path) -> str:
    return hashlib.sha256(p.read_bytes()).hexdigest()


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default="fixtures/stress-synthetic-v1")
    ap.add_argument("--seed", type=int, default=42)
    ap.add_argument("--days", type=int, default=750)
    ap.add_argument("--vintage", default="synthetic-v1")
    args = ap.parse_args()
    if args.days < 200:
        ap.error("--days must be >= 200 (crash regime needs headroom)")
    rng = random.Random(args.seed)
    out = Path(args.out)
    out.mkdir(parents=True, exist_ok=True)
    dates = business_days(date(2023, 1, 2), args.days)
    crash_start = args.days - 50
    crash_len = 25

    def in_crash(i: int) -> bool:
        return crash_start <= i < crash_start + crash_len

    # Latent states.
    level = {b: 0.0 for b in BLOCS}       # cumulative rate-level shocks, per bloc
    slope = {b: 0.0 for b in BLOCS}
    sprd = {"IG_USD": 0.009, "HY_USD": 0.035, "IG_EUR": 0.007}
    vix = 18.0
    oil = 80.0
    gas = 3.0
    fx = {"USD": 0.92, "GBP": 1.17, "JPY": 0.00625}   # EUR per unit
    idx = dict(INDEX_START)
    flat = 100.0
    values: dict[str, list[tuple[date, float]]] = {}

    def push(sid: str, i: int, d: date, v: float) -> None:
        # Deliberate gaps: random 0.4% drops + JP/Asia holidays. Never drop a
        # series' first 5 observations (leading-gap path is tested in OCaml).
        if i >= 5 and rng.random() < 0.004:
            return
        if sid in ("IDX:TOPIX", "IDX:HSI", "YLD:JPY:10Y") and (d.month, d.day) in JP_HOLIDAYS_MD:
            return
        values.setdefault(sid, []).append((d, v))

    for i, d in enumerate(dates):
        crash = in_crash(i)
        vol_mult = 3.0 if crash else 1.0
        world = rng.gauss(-0.015 if crash else 0.0003, 0.011 * vol_mult)
        for name, start in INDEX_START.items():
            ret = INDEX_BETA[name] * world + rng.gauss(0.0, 0.007 * vol_mult)
            idx[name] *= math.exp(ret)
            push(f"IDX:{name}", i, d, idx[name])
        for ccy in fx:
            # Safe havens (USD, JPY) appreciate vs EUR when world falls.
            haven = -0.35 if ccy in ("USD", "JPY") else -0.15
            fx[ccy] *= math.exp(haven * world * 0.4 + rng.gauss(0.0, 0.003))
            push(f"FX:{ccy}", i, d, fx[ccy])
        common_level = rng.gauss(-0.0010 if crash else 0.0, 0.0008)
        for b in BLOCS:
            # Mean-reverting walks: pure random walks drift into the yield
            # floor for months (pinned diffs = degenerate factors downstream).
            level[b] = level[b] * 0.99 + 0.6 * common_level + rng.gauss(0.0, 0.0006)
            slope[b] = slope[b] * 0.99 + rng.gauss(0.0, 0.0005)
            for (tname, ty), base in zip(TENORS, BASE_YIELDS[b]):
                load = (ty - 5.0) / 10.0
                # Per-tenor idiosyncratic noise: without it each curve is
                # exactly rank-2 (level+slope) and PC3/curvature is degenerate.
                y = max(base + level[b] + slope[b] * load + rng.gauss(0.0, 0.0003), -0.01)
                push(f"YLD:{b}:{tname}", i, d, y)
        for sid, drift_crash in (("IG_USD", 0.0015), ("HY_USD", 0.0040), ("IG_EUR", 0.0012)):
            anchor = sprd[sid] * 0.02
            sprd[sid] += (drift_crash if crash else 0.0) - anchor + rng.gauss(0.0, 0.0002 * vol_mult) \
                - 0.004 * world * (2.0 if sid == "HY_USD" else 1.0)
            sprd[sid] = min(max(sprd[sid], 0.0005), 0.25)
            ccy = "EUR" if sid.endswith("EUR") else "USD"
            push(f"SPRD:{sid}", i, d, sprd[sid])
            _ = ccy
        vix += (18.0 - vix) * 0.06 + max(0.0, -world) * 220.0 + rng.gauss(0.0, 0.7) \
            + (2.0 if crash else 0.0)
        vix = min(max(vix, 9.0), 90.0)
        push("VOL:VIX", i, d, vix)
        push("VOL:VIX3M", i, d, vix * 0.85 + 1.5 + rng.gauss(0.0, 0.3))
        oil *= math.exp(0.8 * world + rng.gauss(0.0, 0.018 * vol_mult))
        push("FUT:OIL", i, d, oil)
        gas *= math.exp(rng.gauss(0.0, 0.03))
        push("FUT:GAS", i, d, gas)
        flat *= 1.0 + rng.gauss(0.0, 1e-6)   # near-constant: degenerate-path bait
        push("CONST:FLAT", i, d, flat)

    meta: list[dict[str, str]] = []

    def add_meta(sid, name, family, ccy, unit, conv=""):
        meta.append({
            "series_id": sid, "name": name, "family": family, "currency": ccy,
            "unit": unit, "freq": "D", "adjustment": "synthetic",
            "source": f"gen_stress_panel.py seed={args.seed}", "quote_convention": conv,
        })

    for name in INDEX_START:
        add_meta(f"IDX:{name}", f"{name} index level", "equity_index", INDEX_CCY[name], "index_level")
    for ccy in fx:
        add_meta(f"FX:{ccy}", f"EUR per {ccy}", "fx", "EUR", "fx_rate", f"EUR per 1 {ccy}")
    for b in BLOCS:
        for tname, _ in TENORS:
            add_meta(f"YLD:{b}:{tname}", f"{b} zero yield {tname}", "rates", b, "yield")
    for sid in sprd:
        add_meta(f"SPRD:{sid}", f"{sid} OAS", "credit", "USD" if sid.endswith("USD") else "EUR", "spread")
    add_meta("VOL:VIX", "VIX index", "vol", "USD", "vol_pct")
    add_meta("VOL:VIX3M", "VIX 3M index", "vol", "USD", "vol_pct")
    add_meta("FUT:OIL", "Crude oil front future", "commodity", "USD", "price")
    add_meta("FUT:GAS", "Natural gas front future", "commodity", "USD", "price")
    add_meta("CONST:FLAT", "Near-constant synthetic series", "test", "EUR", "index_level")

    meta_by_id = {m["series_id"]: m for m in meta}
    missing = set(values) - set(meta_by_id)
    assert not missing, f"series without meta: {missing}"
    rows = [(d, sid, v) for sid, obs in values.items() for (d, v) in obs]
    rows.sort(key=lambda r: (r[0], r[1]))
    assert len({(d, s) for d, s, _ in rows}) == len(rows), "duplicate (date, series)"

    panel_path = out / "series_panel.csv"
    with panel_path.open("w", newline="") as f:
        w = csv.writer(f)
        w.writerow(PANEL_COLUMNS)
        for d, sid, v in rows:
            m = meta_by_id[sid]
            w.writerow([d.isoformat(), sid, fmt(v), m["currency"], m["unit"]])
    meta_path = out / "series_meta.csv"
    with meta_path.open("w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=META_COLUMNS)
        w.writeheader()
        w.writerows(sorted(meta, key=lambda m: m["series_id"]))

    manifest = {
        "contract_version": 1,
        "vintage": args.vintage,
        "generated_by": "python/gen_stress_panel.py (synthetic-first, agreed plan D3)",
        "seed": args.seed,
        "date_range": [dates[0].isoformat(), dates[-1].isoformat()],
        "adjustment_policy": "synthetic ground truth: levels are total-return-like by construction",
        "counts": {"series": len(meta), "rows": len(rows), "days": len(dates),
                   "crash_window": [dates[crash_start].isoformat(),
                                     dates[crash_start + crash_len - 1].isoformat()]},
        "files": {
            name: {"sha256": sha(out / name),
                   "rows": len(rows) if name == "series_panel.csv" else len(meta)}
            for name in ("series_panel.csv", "series_meta.csv")
        },
    }
    (out / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n")
    print(f"stress panel vintage={args.vintage} seed={args.seed} days={len(dates)}: "
          f"{len(meta)} series, {len(rows)} rows -> {out}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
