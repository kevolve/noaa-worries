#!/usr/bin/env python3
"""
convert_projections.py - store reef-level SST projections on their model grid.

Source: one wide CSV per climate model and scenario,
    <model>_<ssp>per_ref_daily_sst.csv   (e.g. CNRM-ESM2-1_245per_ref_daily_sst.csv)
one row per reef (first column reefsUNIQUE_ID = GBR reef UNIQUE_ID), one
column per day (MM/DD/YYYY), SST in degrees C. These are reef extractions
from S2P3-R v2.0 downscaled CMIP6 projections (McWhorter et al. 2022,
Global Change Biology 28:5768-5780): every reef in the same model grid cell
carries an identical series.

Grid (inferred from the data, see `grid` below):
    regular 0.1 degree grid, cell centres on multiples of 0.1 degree,
    domain 142.0-157.0 E, 30.0-10.0 S (151 x 201 cells)
    ix = round((lon - 142.0) / 0.1),  iy = round((lat + 30.0) / 0.1)
    cell_id = iy * 151 + ix
    Cell edges fall on NOAA CoralTemp cell edges: each cell covers 2 x 2
    NOAA 0.05 degree cells.

Commands:
    grid      group reefs by identical series (one CSV), assign each series
              to a grid cell, write <out>/cells.csv, reef_cells.csv and
              cell_noaa.csv
    convert   write one parquet per CSV holding each grid cell's series once:
              <out>/data/model=<model>/scenario=ssp<ssp>/sst.parquet
              columns cell_id (int32), date (date32), sst_x100 (int16)
              Every CSV is checked against the reef -> cell table; a reef
              whose series differs from the rest of its cell stops the run.

Usage (run `grid` once, then `convert`):
    python3 convert_projections.py grid
    python3 convert_projections.py convert --workers 4

Source folder: --src, else $CRW_PROJ_ROOT, else the first existing path
under "projection_roots" in crw_config.json. Output defaults to <src>/grid.
"""
from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import os
import re
import sys
import time
from concurrent.futures import ProcessPoolExecutor, as_completed
from pathlib import Path

SCRIPT_DIR = Path(__file__).resolve().parent
sys.path.insert(0, str(SCRIPT_DIR))
import crw_archive as ca  # noqa: E402  (shared package check and config)

FILE_RE = re.compile(r"^(?P<model>.+)_(?P<ssp>\d{3})per_ref_daily_sst\.csv$")
DEFAULT_REEFS = SCRIPT_DIR.parent.parent / "C_gbr" / "gbr_reefs.csv"
REFERENCE_CSV = "CNRM-ESM2-1_245per_ref_daily_sst.csv"

# Grid definition (S2P3-R GBR domain, 10 km ~ 0.1 degree)
RES, LON0, LAT0, NX, NY = 0.1, 142.0, -30.0, 151, 201
CELLS_PER_GROUP = 20


def cell_id(ix, iy):
    return iy * NX + ix


def cell_centre(cid):
    iy, ix = divmod(int(cid), NX)
    return round(LON0 + RES * ix, 2), round(LAT0 + RES * iy, 2)


def noaa_cells(lon, lat):
    """The four NOAA CoralTemp cell_ids covered by a 0.1 degree cell."""
    out = []
    for y in (lat + 0.025, lat - 0.025):
        for x in (lon - 0.025, lon + 0.025):
            ix = int(round((x - ca.LON0) / ca.RES))
            iy = int(round((ca.LAT0 - y) / ca.RES))
            out.append(iy * ca.NLON + ix)
    return out


def resolve_src(cfg, src=None):
    if src:
        return Path(src)
    if os.environ.get("CRW_PROJ_ROOT"):
        return Path(os.environ["CRW_PROJ_ROOT"])
    for p in cfg.get("projection_roots", {}).values():
        if Path(p).is_dir():
            return Path(p)
    sys.exit("No projection folder found. Use --src, set CRW_PROJ_ROOT, or edit "
             "'projection_roots' in crw_config.json.")


def line_series(csv_path):
    """Yield (reef_uid, md5 of the value text, value text) for each row."""
    with open(csv_path) as f:
        f.readline()
        for line in f:
            uid, _, rest = line.rstrip("\r\n").partition(",")
            yield uid.strip(), hashlib.md5(rest.encode()).hexdigest(), rest


# --------------------------------------------------------------------------
# grid: assign each distinct series to a grid cell
# --------------------------------------------------------------------------

def assign_cells(groups, reefs):
    """
    groups: dict series_hash -> list of reef_uid
    reefs:  DataFrame with unique_id, lon, lat
    Each series is placed on a distinct grid cell, minimising the summed
    squared distance from its reefs to the cell centre (optimal assignment).
    """
    import numpy as np
    import pandas as pd
    from scipy.optimize import linear_sum_assignment

    pos = reefs.set_index("unique_id")[["lon", "lat"]]
    kx = 111.32 * np.cos(np.deg2rad(-18.0))   # km per degree longitude near the GBR
    ky = 110.57
    located = {h: [u for u in us if u in pos.index] for h, us in groups.items()}
    hashes = [h for h, us in located.items() if us]

    cand = set()
    for h in hashes:
        p = pos.loc[located[h]]
        for ix0, iy0 in zip(np.rint((p.lon - LON0) / RES).astype(int),
                            np.rint((p.lat - LAT0) / RES).astype(int)):
            for dx in range(-2, 3):
                for dy in range(-2, 3):
                    if 0 <= ix0 + dx < NX and 0 <= iy0 + dy < NY:
                        cand.add((ix0 + dx, iy0 + dy))
    cand = np.array(sorted(cand))
    cx, cy = LON0 + RES * cand[:, 0], LAT0 + RES * cand[:, 1]
    cost = np.empty((len(hashes), len(cand)))
    for k, h in enumerate(hashes):
        p = pos.loc[located[h]]
        cost[k] = (((p.lon.values[:, None] - cx) * kx) ** 2 +
                   ((p.lat.values[:, None] - cy) * ky) ** 2).sum(0)
    rows, cols = linear_sum_assignment(cost)
    return {hashes[r]: int(cell_id(*cand[c])) for r, c in zip(rows, cols)}


def cmd_grid(args, cfg):
    import numpy as np
    import pandas as pd
    from scipy.spatial import cKDTree

    src = resolve_src(cfg, args.src)
    out = Path(args.out) if args.out else src / "grid"
    ref = src / args.reference
    if not ref.exists():
        found = sorted(src.glob("*_ref_daily_sst.csv"))
        if not found:
            sys.exit(f"No projection CSVs in {src}")
        ref = found[0]
    reefs = pd.read_csv(args.reefs, dtype={"unique_id": str})
    print(f"Grouping reefs by identical series in {ref.name} ...", flush=True)
    groups, order = {}, []
    for uid, h, _ in line_series(ref):
        groups.setdefault(h, []).append(uid)
        order.append((uid, h))
    print(f"  {len(order)} reefs, {len(groups)} distinct series")

    cell_of = assign_cells(groups, reefs)
    unlocated = [h for h in groups if h not in cell_of]
    for k, h in enumerate(unlocated, 1):          # series with no reef coordinates
        cell_of[h] = -k

    reef_cells = pd.DataFrame([(u, cell_of[h]) for u, h in order],
                              columns=["reef_uid", "cell_id"])

    # Quality: for each reef with coordinates, is its own cell the nearest
    # of all occupied cells? (expected if reefs outside modelled cells were
    # filled from the nearest modelled cell)
    occ = np.array(sorted(c for c in set(cell_of.values()) if c >= 0))
    cen = np.array([cell_centre(c) for c in occ])
    kx = np.cos(np.deg2rad(-18.0))
    m = reef_cells.merge(reefs[["unique_id", "lon", "lat"]], left_on="reef_uid",
                         right_on="unique_id", how="left")
    has = (m.lon.notna() & (m.cell_id >= 0)).to_numpy()
    sub = m.loc[has]
    _, nn = cKDTree(cen * [kx, 1]).query(sub[["lon", "lat"]].to_numpy() * [kx, 1])
    nearest = np.full(len(m), np.nan)
    inside = np.full(len(m), np.nan)
    nearest[has] = occ[nn] == sub.cell_id.to_numpy()
    own_ix = np.rint((sub.lon.to_numpy() - LON0) / RES).astype(int)
    own_iy = np.rint((sub.lat.to_numpy() - LAT0) / RES).astype(int)
    inside[has] = cell_id(own_ix, own_iy) == sub.cell_id.to_numpy()
    m["nearest_ok"], m["inside"] = nearest, inside

    cells = (m.groupby("cell_id")
              .agg(n_reefs=("reef_uid", "size"),
                   n_reefs_located=("lon", "count"),
                   share_nearest=("nearest_ok", "mean"),
                   share_inside=("inside", "mean"))
              .reset_index())
    cells["lon"] = [cell_centre(c)[0] if c >= 0 else np.nan for c in cells.cell_id]
    cells["lat"] = [cell_centre(c)[1] if c >= 0 else np.nan for c in cells.cell_id]
    cells = cells[["cell_id", "lon", "lat", "n_reefs", "n_reefs_located",
                   "share_nearest", "share_inside"]]
    noaa = pd.DataFrame([(c, n) for c, lo, la in zip(cells.cell_id, cells.lon, cells.lat)
                         if c >= 0 for n in noaa_cells(lo, la)],
                        columns=["cell_id", "noaa_cell_id"])

    out.mkdir(parents=True, exist_ok=True)
    cells.round(4).to_csv(out / "cells.csv", index=False)
    reef_cells.to_csv(out / "reef_cells.csv", index=False)
    noaa.to_csv(out / "cell_noaa.csv", index=False)
    print(f"  {int((cells.cell_id >= 0).sum())} series placed on grid cells, "
          f"{len(unlocated)} without reef coordinates (negative cell_id)")
    print(f"  reefs whose nearest occupied cell is their own: "
          f"{m.nearest_ok.mean():.1%}; inside their cell: {m.inside.mean():.1%}")
    print(f"  wrote {out}/cells.csv, reef_cells.csv, cell_noaa.csv")
    return 0


# --------------------------------------------------------------------------
# convert: one series per cell per CSV
# --------------------------------------------------------------------------

def convert_csv(csv_path, out_file, reef_cell):
    import numpy as np
    import pyarrow as pa
    import pyarrow.parquet as pq

    t0 = time.time()
    with open(csv_path) as f:
        header = f.readline().rstrip("\r\n").split(",")
    dates = np.array([dt.datetime.strptime(h, "%m/%d/%Y").date() for h in header[1:]],
                     dtype="datetime64[D]")
    nd = dates.size
    seen, series, missing, vmin, vmax = {}, {}, 0, np.inf, -np.inf
    for uid, h, rest in line_series(csv_path):
        if uid not in reef_cell:
            raise ValueError(f"reef {uid} is not in reef_cells.csv; re-run `grid`")
        c = reef_cell[uid]
        if c in seen:
            if seen[c][0] != h:
                raise ValueError(f"reef {uid} differs from reef {seen[c][1]} in cell {c}: "
                                 "the reef grouping is not the same in this file")
            continue
        seen[c] = (h, uid)
        vals = rest.split(",")
        if len(vals) != nd:
            raise ValueError(f"reef {uid} has {len(vals)} values, expected {nd}")
        if "NA" in rest or ",," in rest or rest.endswith(",") or rest.startswith(","):
            vals = ["nan" if v in ("", "NA", "NaN") else v for v in vals]
        x = np.array(vals, dtype="f8")
        miss = np.isnan(x)
        missing += int(miss.sum())
        if not miss.all():
            vmin, vmax = min(vmin, np.nanmin(x)), max(vmax, np.nanmax(x))
        series[c] = (np.rint(np.where(miss, 0, x) * 100).astype("i2"), miss)
    if set(seen) != set(reef_cell.values()):
        raise ValueError("this file lacks cells present in reef_cells.csv")

    schema = pa.schema([("cell_id", pa.int32()), ("date", pa.date32()),
                        ("sst_x100", pa.int16())])
    meta = {"source_file": Path(csv_path).name, "value_column": "sst_x100",
            "scale_factor": "0.01", "units": "degrees_Celsius",
            "grid": "0.1 deg; cell_id = iy*151 + ix; lon = 142.0 + 0.1*ix; lat = -30.0 + 0.1*iy",
            "n_days": str(nd), "first_date": str(dates[0]), "last_date": str(dates[-1])}
    out_file = Path(out_file)
    out_file.parent.mkdir(parents=True, exist_ok=True)
    tmp = out_file.with_name(out_file.name + ".tmp")
    date_arr = pa.array(dates, type=pa.date32())
    ids = sorted(series)
    with pq.ParquetWriter(tmp, schema.with_metadata(meta), compression="zstd",
                          compression_level=9, use_dictionary=False,
                          column_encoding={c: "DELTA_BINARY_PACKED" for c in schema.names},
                          write_statistics=True) as w:
        for k in range(0, len(ids), CELLS_PER_GROUP):
            block = ids[k:k + CELLS_PER_GROUP]
            t = pa.table({
                "cell_id": pa.array(np.repeat(np.array(block, dtype="i4"), nd)),
                "date": pa.concat_arrays([date_arr] * len(block)),
                "sst_x100": pa.array(np.concatenate([series[c][0] for c in block]),
                                     mask=np.concatenate([series[c][1] for c in block])),
            }, schema=schema)
            w.write_table(t, row_group_size=t.num_rows)
    os.replace(tmp, out_file)
    return {"file": Path(csv_path).name, "cells": len(ids), "days": nd, "missing": missing,
            "min": vmin, "max": vmax, "mb": out_file.stat().st_size / 1e6,
            "src_mb": Path(csv_path).stat().st_size / 1e6, "secs": time.time() - t0}


def cmd_convert(args, cfg):
    import pandas as pd
    src = resolve_src(cfg, args.src)
    out = Path(args.out) if args.out else src / "grid"
    rc_path = out / "reef_cells.csv"
    if not rc_path.exists():
        sys.exit(f"{rc_path} not found. Run `convert_projections.py grid` first.")
    rc = pd.read_csv(rc_path, dtype={"reef_uid": str})
    reef_cell = dict(zip(rc.reef_uid, rc.cell_id.astype(int)))

    csvs = sorted(src.glob("*_ref_daily_sst.csv"))
    if args.files:
        csvs = [c for c in csvs if c.name in set(args.files)]
    jobs = []
    for c in csvs:
        m = FILE_RE.match(c.name)
        if not m:
            print(f"  SKIP  {c.name} (unrecognised name)")
            continue
        o = out / "data" / f"model={m['model']}" / f"scenario=ssp{m['ssp']}" / "sst.parquet"
        newer = o.exists() and o.stat().st_mtime >= max(c.stat().st_mtime, rc_path.stat().st_mtime)
        if newer and not args.force:
            print(f"  SKIP  {c.name} (already converted)")
            continue
        jobs.append((c, o))
    print(f"Source: {src}\nOutput: {out}\n{len(jobs)} file(s) to convert", flush=True)

    failed = 0
    with ProcessPoolExecutor(max_workers=args.workers) as ex:
        futs = {ex.submit(convert_csv, c, o, reef_cell): c.name for c, o in jobs}
        for fut in as_completed(futs):
            try:
                r = fut.result()
                print(f"  OK    {r['file']}: {r['cells']} cells x {r['days']} days, "
                      f"{r['min']:.2f} to {r['max']:.2f} C, {r['missing']} missing, "
                      f"{r['src_mb']:.0f} MB -> {r['mb']:.0f} MB in {r['secs']:.0f} s", flush=True)
            except Exception as e:
                failed += 1
                print(f"  FAIL  {futs[fut]}: {e}", flush=True)
    return int(failed > 0)


def main(argv=None):
    p = argparse.ArgumentParser(description=__doc__,
                                formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--src", help="folder holding the projection CSVs")
    p.add_argument("--out", help="output folder (default <src>/grid)")
    p.add_argument("--config", help="path to crw_config.json")
    sub = p.add_subparsers(dest="cmd", required=True)
    g = sub.add_parser("grid", help="assign reefs and series to grid cells")
    g.add_argument("--reference", default=REFERENCE_CSV, help="CSV used for the grouping")
    g.add_argument("--reefs", default=str(DEFAULT_REEFS),
                   help="reef table with unique_id, lon, lat")
    c = sub.add_parser("convert", help="write one parquet per CSV")
    c.add_argument("--files", nargs="+", help="convert only these CSV file names")
    c.add_argument("--workers", type=int, default=2,
                   help="files converted in parallel (~1 GB RAM each)")
    c.add_argument("--force", action="store_true", help="rebuild existing outputs")
    args = p.parse_args(argv)

    ca.require_packages(extra={"scipy": "1.5"} if args.cmd == "grid" else None)
    cfg = ca.load_config(args.config)
    return {"grid": cmd_grid, "convert": cmd_convert}[args.cmd](args, cfg)


if __name__ == "__main__":
    sys.exit(main())
