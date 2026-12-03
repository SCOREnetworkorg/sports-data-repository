#!/usr/bin/env python3
"""NFL wind / temperature props backtest, 2014-2025 regular seasons.

Python rewrite of the original one-off C# script (which is lost).  It implements
the method described in README.md:

  * Indoor = roof in {dome, closed}; outdoor = roof in {outdoors, open}.
  * Wind buckets (outdoor, wind recorded): calm 0-9, breezy 10-14, windy 15-19,
    very windy 20+, combined 15+.  Temperature buckets (outdoor, temp recorded):
    <=25, 26-40, 41-79, 80+ F.
  * Baseline = the player's season mean of the stat excluding the current game
    (leave-one-out), needing >= 4 other games that season and a per-market
    minimum baseline (see MARKETS).
  * Effect = mean((stat - baseline) / baseline) over player-games in a bucket.
  * Over rate = share of player-games with stat > floor(baseline) + 0.5.
  * Delta = bucket effect - reference effect (outdoor calm for wind and indoor;
    outdoor 41-79 F for temperature).
  * 95% CI = delta +/- 1.96 * game-clustered standard error (normal approx;
    cluster variance uses the G/(G-1) small-sample correction).
  * Kicking points are not a nflverse column: 3 * fg_made + pat_made.
  * Confounder check = wind 15+ vs calm, both restricted to games in which both
    teams' season points per game are in the middle 50% of team-seasons.

Usage:
    python backtest.py --data DIR --out DIR

DIR (data) must contain games.csv and stats_player_week_{2014..2025}.csv.
Needs only numpy and pandas.  Nothing is downloaded by this script.
"""
import argparse
import math
import os
import time

import numpy as np
import pandas as pd

SEASONS = range(2014, 2025 + 1)
MIN_OTHER_GAMES = 4          # leave-one-out baseline needs >= 4 other games
Z = 1.959964                  # normal 97.5th percentile
CONFOUNDER_LO_Q, CONFOUNDER_HI_Q = 0.25, 0.75   # "middle 50%" of team-seasons

# Market definitions: (label, positions, stat key, minimum baseline).
# The minimum baseline drops player-games whose leave-one-out baseline is below
# it (avoids dividing by a tiny number).  QB passing yards >= 100, WR/TE
# receiving yards >= 20 and K FG made >= 0.5 were stated in the original method
# notes.  The other minimums were NOT stated; they were inferred by searching
# values until the published numbers were reproduced (see CODE.md).  Inferred:
# QB completions 10, QB attempts 15, QB TDs 0.5, QB rush yds 10, QB carries 2,
# RB rush yds 20, RB carries 6, RB receptions 1.5, RB rec yds 10, WR/TE
# receptions 2, K kicking points 4.  Those for QB rushing and RB receiving yards
# rest on only 1-2 published cells each, so they are the weakest inferences.
MARKETS = {
    "QB passing yards":      (("QB",),        "passing_yards",   100.0),
    "QB completions":        (("QB",),        "completions",     10.0),
    "QB pass attempts":      (("QB",),        "attempts",        15.0),
    "QB passing TDs":        (("QB",),        "passing_tds",     0.5),
    "QB rushing yards":      (("QB",),        "rushing_yards",   10.0),
    "QB rushing carries":    (("QB",),        "carries",         2.0),
    "RB rush yards":         (("RB",),        "rushing_yards",   20.0),
    "RB rush carries":       (("RB",),        "carries",         6.0),
    "RB receptions":         (("RB",),        "receptions",      1.5),
    "RB receiving yards":    (("RB",),        "receiving_yards", 10.0),
    "WR/TE receptions":      (("WR", "TE"),   "receptions",      2.0),
    "WR/TE receiving yards": (("WR", "TE"),   "receiving_yards", 20.0),
    "K FG made":             (("K",),         "fg_made",         0.5),
    "K kicking points":      (("K",),         "kicking_points",  4.0),
}

WIND_BUCKETS = {
    "Calm 0-9 mph":       lambda g: g.outdoor & g.wind.notna() & (g.wind < 10),
    "Breezy 10-14 mph":   lambda g: g.outdoor & g.wind.notna() & (g.wind >= 10) & (g.wind < 15),
    "Windy 15-19 mph":    lambda g: g.outdoor & g.wind.notna() & (g.wind >= 15) & (g.wind < 20),
    "Very windy 20+ mph": lambda g: g.outdoor & g.wind.notna() & (g.wind >= 20),
    "Windy 15+ mph combined": lambda g: g.outdoor & g.wind.notna() & (g.wind >= 15),
}
TEMP_BUCKETS = {
    "Temp <=25F":  lambda g: g.outdoor & g.temp.notna() & (g.temp <= 25),
    "Temp 26-40F": lambda g: g.outdoor & g.temp.notna() & (g.temp > 25) & (g.temp <= 40),
    "Temp 41-79F": lambda g: g.outdoor & g.temp.notna() & (g.temp > 40) & (g.temp < 80),
    "Temp 80+F":   lambda g: g.outdoor & g.temp.notna() & (g.temp >= 80),
}


# --------------------------------------------------------------------------
# Loading
# --------------------------------------------------------------------------
def load_games(data_dir):
    g = pd.read_csv(os.path.join(data_dir, "games.csv"))
    g = g[(g.game_type == "REG") & g.season.isin(SEASONS)].copy()
    g["indoor"] = g.roof.isin(["dome", "closed"])
    g["outdoor"] = g.roof.isin(["outdoors", "open"])
    return g.reset_index(drop=True)


def load_players(data_dir, games):
    frames = []
    for s in SEASONS:
        f = pd.read_csv(os.path.join(data_dir, f"stats_player_week_{s}.csv"), low_memory=False)
        frames.append(f)
    p = pd.concat(frames, ignore_index=True)
    p = p[(p.season_type == "REG") & p.position.isin(["QB", "RB", "WR", "TE", "K"])].copy()
    # nflverse has no "kicking points" column: derive it (3 per FG + 1 per PAT).
    p["kicking_points"] = 3 * p["fg_made"].fillna(0) + p["pat_made"].fillna(0)
    n_before = len(p)
    p = p[p.game_id.isin(games.game_id)]
    return p.reset_index(drop=True), n_before - len(p)


def add_baseline(p, positions, stat):
    """Rows for one market with leave-one-out season baseline and n_other."""
    d = p[p.position.isin(positions)][["player_id", "season", "game_id", stat]].copy()
    d = d.rename(columns={stat: "x"})
    d["x"] = d["x"].fillna(0.0)
    grp = d.groupby(["player_id", "season"])["x"]
    n = grp.transform("size")
    tot = grp.transform("sum")
    d["n_other"] = n - 1
    d["base"] = (tot - d["x"]) / (n - 1).where(n > 1)
    return d


# --------------------------------------------------------------------------
# Statistics
# --------------------------------------------------------------------------
def bucket_stats(rows):
    """Per-game sums for the game-clustered mean of effect.

    Returns (mean effect, variance of the mean, over rate, n player-games)."""
    e = rows["eff"].to_numpy()
    n = len(e)
    if n == 0:
        return math.nan, math.nan, math.nan, 0
    m = e.mean()
    # ratio estimator clustered by game: sum_g (sum_i (e_i - m))^2 / n^2
    resid = pd.Series(e - m).groupby(rows["game_id"].to_numpy()).sum().to_numpy()
    G = len(resid)
    var =(resid ** 2).sum() / n ** 2 * (G / (G - 1) if G > 1 else 1.0)  # small-sample cluster correction
    over = rows["over"].mean()
    return m, var, over, n


def compare(rows, ref_rows):
    m1, v1, o1, n1 = bucket_stats(rows)
    m0, v0, o0, n0 = bucket_stats(ref_rows)
    delta = m1 - m0
    se = math.sqrt(v1 + v0)
    return {
        "delta_pct": 100 * delta,
        "ci95_low": 100 * (delta - Z * se),
        "ci95_high": 100 * (delta + Z * se),
        "over_rate_pct": 100 * o1,
        "over_rate_diff_vs_calm_pp": 100 * (o1 - o0),
        "n_player_games": n1,
        "n_ref_player_games": n0,
    }


def prepare_market(p, games, label):
    positions, stat, min_base = MARKETS[label]
    d = add_baseline(p, positions, stat)
    d = d[(d.n_other >= MIN_OTHER_GAMES) & (d.base >= min_base)].copy()
    d["eff"] = (d["x"] - d["base"]) / d["base"]
    d["over"] = d["x"] > (np.floor(d["base"]) + 0.5)
    return d.merge(games[["game_id", "wind", "temp", "indoor", "outdoor"]], on="game_id", how="left")


# --------------------------------------------------------------------------
# Main analysis
# --------------------------------------------------------------------------
def mid_scoring_games(games):
    """Game ids where both teams' season points/game are in the middle 50%."""
    home = games[["season", "home_team", "home_score"]].set_axis(["season", "team", "pts"], axis=1)
    away = games[["season", "away_team", "away_score"]].set_axis(["season", "team", "pts"], axis=1)
    ts = pd.concat([home, away]).groupby(["season", "team"])["pts"].mean().rename("ppg").reset_index()
    # "Middle 50%": cut points are the values at sorted index floor(n/4) and
    # floor(3n/4) (simple index percentiles, no interpolation).  This reproduces
    # the published 19.7-25.9 ppg band and the 45 / 336 game counts; pandas'
    # interpolated quantile gives 44 / 329.
    v = np.sort(ts.ppg.to_numpy())
    lo, hi = float(v[int(len(v) * CONFOUNDER_LO_Q)]), float(v[int(len(v) * CONFOUNDER_HI_Q)])
    ppg = ts.set_index(["season", "team"])["ppg"]
    h = ppg.reindex(list(zip(games.season, games.home_team))).to_numpy()
    a = ppg.reindex(list(zip(games.season, games.away_team))).to_numpy()
    ok = (h >= lo) & (h <= hi) & (a >= lo) & (a <= hi)
    return set(games.game_id[ok]), lo, hi


def run(data_dir, out_dir):
    t0 = time.time()
    games = load_games(data_dir)
    players, unmatched = load_players(data_dir, games)
    os.makedirs(out_dir, exist_ok=True)

    # ---- games per bucket -------------------------------------------------
    n_weeks = games[["season", "week"]].drop_duplicates().shape[0]
    bucket_games = {"Indoor": games.indoor}
    for k, f in WIND_BUCKETS.items():
        bucket_games[k] = f(games)
    for k, f in TEMP_BUCKETS.items():
        bucket_games[k] = f(games)
    mid_ids, lo, hi = mid_scoring_games(games)
    bucket_games["Wind 15+ and mid-scoring teams"] = (
        WIND_BUCKETS["Windy 15+ mph combined"](games) & games.game_id.isin(mid_ids))
    order = ["Indoor", "Calm 0-9 mph", "Breezy 10-14 mph", "Windy 15-19 mph",
             "Very windy 20+ mph", "Windy 15+ mph combined", "Temp <=25F", "Temp 26-40F",
             "Temp 41-79F", "Temp 80+F", "Wind 15+ and mid-scoring teams"]
    gpb = pd.DataFrame({"bucket": order,
                        "games": [int(bucket_games[b].sum()) for b in order]})
    gpb["per_week"] = (gpb.games / n_weeks).round(2)
    gpb.to_csv(os.path.join(out_dir, "games-per-bucket.csv"), index=False)

    facts = {
        "games": len(games), "weeks": n_weeks,
        "roof": games.roof.value_counts().to_dict(),
        "player_games": len(players), "unmatched_player_rows": unmatched,
        "outdoor_blank_temp_or_wind": int((games.outdoor & (games.temp.isna() | games.wind.isna())).sum()),
        "mid_scoring_ppg_range": (round(lo, 2), round(hi, 2)),
    }

    # ---- per-market comparisons -------------------------------------------
    wind_rows, temp_rows, conf_rows, indoor_rows, breezy_rows, vwindy_rows = [], [], [], [], [], []
    for label in MARKETS:
        d = prepare_market(players, games, label)
        calm = d[WIND_BUCKETS["Calm 0-9 mph"](d)]
        # Wind comparisons vs outdoor calm
        for name, tag, store in (("Windy 15+ mph combined", "15+", wind_rows),
                                 ("Windy 15-19 mph", "15-19", wind_rows),
                                 ("Very windy 20+ mph", None, vwindy_rows),
                                 ("Breezy 10-14 mph", None, breezy_rows)):
            res = compare(d[WIND_BUCKETS[name](d)], calm)
            res["market"] = label
            if tag:
                res["bucket"] = tag
            store.append(res)
        # Indoor vs outdoor calm
        res = compare(d[d.indoor], calm)
        res["market"] = label
        indoor_rows.append(res)
        # Temperature vs outdoor 41-79
        ref = d[TEMP_BUCKETS["Temp 41-79F"](d)]
        for name in ("Temp 26-40F", "Temp <=25F", "Temp 80+F"):
            res = compare(d[TEMP_BUCKETS[name](d)], ref)
            res["market"] = label
            res["temp_bucket_f"] = name.replace("Temp ", "").replace("F", "")
            temp_rows.append(res)
        # Confounder check: mid-scoring teams only
        mid = d.game_id.isin(mid_ids)
        res = compare(d[WIND_BUCKETS["Windy 15+ mph combined"](d) & mid],
                      d[WIND_BUCKETS["Calm 0-9 mph"](d) & mid])
        res["market"] = label
        conf_rows.append(res)

    all_wind = pd.DataFrame(wind_rows)
    games_n = {"15+": int(bucket_games["Windy 15+ mph combined"].sum()),
               "15-19": int(bucket_games["Windy 15-19 mph"].sum())}

    def verdict(r, n_games):
        meets = (abs(r.delta_pct) >= 5 and (r.ci95_low > 0 or r.ci95_high < 0) and n_games >= 150)
        return "yes" if meets else "no"

    r15 = all_wind[all_wind.bucket == "15+"].drop(columns="bucket").copy()
    r1519 = all_wind[all_wind.bucket == "15-19"].drop(columns="bucket").copy()
    r15["meets_numeric_bar"] = [verdict(r, games_n["15+"]) for r in r15.itertuples()]
    r1519["meets_numeric_bar"] = [verdict(r, games_n["15-19"]) for r in r1519.itertuples()]
    cols = ["market", "delta_pct", "ci95_low", "ci95_high", "over_rate_pct",
            "over_rate_diff_vs_calm_pp", "n_player_games", "n_ref_player_games", "meets_numeric_bar"]
    r15[cols].round(6).to_csv(os.path.join(out_dir, "results-wind15.csv"), index=False)
    r1519[cols].round(6).to_csv(os.path.join(out_dir, "results-wind15-19.csv"), index=False)

    t = pd.DataFrame(temp_rows)
    tg = {"26-40": int(bucket_games["Temp 26-40F"].sum()), "<=25": int(bucket_games["Temp <=25F"].sum()),
          "80+": int(bucket_games["Temp 80+F"].sum())}
    t["games"] = t.temp_bucket_f.map(tg)
    t["meets_numeric_bar"] = [verdict(r, r.games) for r in t.itertuples()]
    # the published temperature table calls this market "RB carries"
    t["market"] = t["market"].replace({"RB rush carries": "RB carries"})
    t[["market", "temp_bucket_f", "games", "delta_pct", "ci95_low", "ci95_high", "over_rate_pct",
       "n_player_games", "meets_numeric_bar"]].round(6).to_csv(
        os.path.join(out_dir, "results-temperature.csv"), index=False)

    pd.DataFrame(conf_rows)[cols[:-1]].round(6).to_csv(
        os.path.join(out_dir, "results-confounder-midscoring.csv"), index=False)
    pd.DataFrame(indoor_rows)[cols[:-1]].round(6).to_csv(
        os.path.join(out_dir, "results-indoor.csv"), index=False)
    pd.DataFrame(breezy_rows)[cols[:-1]].round(6).to_csv(
        os.path.join(out_dir, "results-breezy.csv"), index=False)
    pd.DataFrame(vwindy_rows)[cols[:-1]].round(6).to_csv(
        os.path.join(out_dir, "results-wind20.csv"), index=False)

    print("Data facts:", facts)
    print(gpb.to_string(index=False))
    print(f"Done in {time.time() - t0:.1f}s; output in {out_dir}")
    return facts


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--data", required=True, help="folder with games.csv and stats_player_week_*.csv")
    ap.add_argument("--out", required=True, help="folder to write result CSVs into")
    a = ap.parse_args()
    run(a.data, a.out)


if __name__ == "__main__":
    main()
