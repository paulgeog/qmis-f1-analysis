"""
Starting position vs. finishing position, Formula One 2014-2021 (Appendix C).

Data: Ergast tables in the replication package of van Kesteren & Bergkamp
(2023b), folder dat/f1db_csv of https://github.com/vankesteren/f1model.

Finishers are defined as in the authors' 01_prep_data.R (compute_classified):
within each race, everyone placed at or above the last driver whose status is
"Finished" or "+n Lap(s)" counts as finished. Only these finishers are used.
Rows are sorted by finishing position first, which gives 2,671 finisher rows;
the authors' processed data contain 2,677 because six retirements in the 2015
Russian Grand Prix are marked as finished there (see README).

The starting position is measured in two ways:
  qualifying : qualifying position (qualifying.csv, column "position")
  grid       : actual starting position (results.csv, column "grid");
               grid = 0 means a pit-lane start and is placed behind everyone.
Grid penalties, pit-lane starts and the 2021 sprint races make the two differ.

Within each race, the finishers are ranked by starting position and by
finishing position, so that retirements of other drivers do not count as
places gained.
  raw difference      = finishing rank - starting rank
                        (positive = finished lower than started)
  expected difference = mean raw difference of all finishers who started
                        from the same starting rank
  adjusted difference = raw difference - expected difference
The adjustment removes the ceiling/floor effect: a driver starting near the
front can mostly only lose places, one near the back can mostly only gain.

Only drivers with at least MIN_FINISHES finished races are reported.

Usage (from the repository root, after running setup.sh):
    python python/start_vs_finish.py
Outputs go to results/.
"""

import sys
from pathlib import Path

import pandas as pd

DATA = Path(sys.argv[1]) if len(sys.argv) > 1 else Path("f1model/dat/f1db_csv")
OUT = Path("results")
MIN_FINISHES = 30
YEARS = (2014, 2021)


def read(name):
    return pd.read_csv(DATA / f"{name}.csv", na_values="\\N")


def load_finishers():
    races = read("races")
    races = races[races["year"].between(*YEARS)][["raceId", "year", "round"]]
    res = read("results").merge(races, on="raceId")
    res = res.merge(read("status"), on="statusId")
    qual = read("qualifying")[["raceId", "driverId", "position"]]
    res = res.merge(qual.rename(columns={"position": "quali_pos"}),
                    on=["raceId", "driverId"], how="left")
    drivers = read("drivers")[["driverId", "driverRef", "forename", "surname"]]
    res = res.merge(drivers, on="driverId")

    # classified finishers, as in compute_classified() of 01_prep_data.R
    res = res.sort_values(["raceId", "positionOrder"])
    is_running = (res["status"] == "Finished") | res["status"].str.startswith("+")

    keep = []
    for _, g in res.groupby("raceId", sort=False):
        flags = is_running.loc[g.index].to_numpy()
        last = flags.nonzero()[0].max() if flags.any() else -1
        keep.extend([i <= last for i in range(len(g))])
    res["finished"] = keep
    fin = res[res["finished"]].copy()

    fin["grid_eff"] = fin["grid"].where(fin["grid"] > 0, 99)  # pit lane -> back
    return fin


def analyse(fin, start_col, label):
    d = fin.dropna(subset=[start_col]).copy()
    d["start_rank"] = d.groupby("raceId")[start_col].rank(method="first")
    d["finish_rank"] = d.groupby("raceId")["positionOrder"].rank(method="first")
    d["raw"] = d["finish_rank"] - d["start_rank"]
    d["expected"] = d.groupby("start_rank")["raw"].transform("mean")
    d["adj"] = d["raw"] - d["expected"]

    per_season = d.groupby(["driverRef", "year"])["adj"].mean()
    seasons = per_season.groupby("driverRef").agg(
        seasons=lambda s: len(s), seasons_worse=lambda s: int((s > 0).sum()))

    out = d.groupby(["driverRef", "forename", "surname"]).agg(
        races=("raw", "size"),
        mean_start_rank=("start_rank", "mean"),
        mean_finish_rank=("finish_rank", "mean"),
        raw_diff=("raw", "mean"),
        adj_diff=("adj", "mean"),
    ).reset_index().merge(seasons, left_on="driverRef", right_index=True)
    out = out[out["races"] >= MIN_FINISHES].sort_values("adj_diff", ascending=False)
    out.round(2).to_csv(OUT / f"appendix_c_{label}.csv", index=False)
    per_season.round(2).unstack().to_csv(OUT / f"appendix_c_{label}_by_season.csv")
    return out


def main():
    OUT.mkdir(exist_ok=True)
    fin = load_finishers()
    print(f"Races: {fin['raceId'].nunique()}, finisher rows: {len(fin)}")

    q = analyse(fin, "quali_pos", "qualifying")
    g = analyse(fin, "grid_eff", "grid")

    # how often does the starting grid differ from the qualifying position?
    both = fin.dropna(subset=["quali_pos"]).copy()
    both["q_rank"] = both.groupby("raceId")["quali_pos"].rank(method="first")
    both["g_rank"] = both.groupby("raceId")["grid_eff"].rank(method="first")
    both["differs"] = both["q_rank"] != both["g_rank"]
    diff = both.groupby("driverRef").agg(races=("differs", "size"),
                                         races_grid_differs=("differs", "sum"))
    diff = diff[diff["races"] >= MIN_FINISHES]
    diff.to_csv(OUT / "appendix_c_grid_vs_qualifying_count.csv")
    print(f"Finisher rows where start rank differs: {both['differs'].sum()} "
          f"of {len(both)} ({100 * both['differs'].mean():.1f}%)")

    cols = ["surname", "races", "raw_diff", "adj_diff", "seasons", "seasons_worse"]
    comp = q[cols].merge(g[cols[1:] + ["surname"]], on="surname",
                         suffixes=("_quali", "_grid"))
    comp.round(2).to_csv(OUT / "appendix_c_comparison.csv", index=False)
    print("\nTop 10 by adjusted difference (grid), with qualifying for comparison:")
    print(comp.sort_values("adj_diff_grid", ascending=False).head(10).round(2)
          .to_string(index=False))
    print("\nBottom 5 (gain most places, grid):")
    print(comp.sort_values("adj_diff_grid").head(5).round(2).to_string(index=False))


if __name__ == "__main__":
    main()
