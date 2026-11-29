#!/usr/bin/env python3
"""Outcomes, referral and equity after a first cardiovascular admission in JKN.

Writes the aggregate tables of outcomes after a first admission (30-day mortality, readmission, survival) by patient
type, age, sex and geography, overall and year by year, that the paper reads as cv_outcomes_strata.csv. The episode,
index and death definitions follow the survival analysis of the cardiometabolic cohort line for line.

Run: python3 c11_cv_outcomes_equity.py   (reads the hospital claims extract named by the variables of .env.example,
checks its sha256 against the extract manifest, writes aggregates only).

Definitions:
- Inpatient episode, index admission, recorded death: as c09 (see its docstring). Index = a person's
  first episode for the condition, discharged 2016-2023, aged 18 and over, weighted by PSTV15.
- 30-DAY MORTALITY is in-hospital only: the membership file carries a death YEAR, not a date, so a
  death at home inside 30 days cannot be seen. Reported as "died in hospital within 30 days of
  admission", a floor, beside the share dead by the end of the discharge year for contrast.
- READMISSION: a later inpatient episode starting within 30 or 90 days of a live discharge, counted
  for any cause and for the same condition. People who die in hospital at the index admission are out
  of the denominator; a death before the window ends censors nobody because the event is observed.
- INCIDENCE OF SERVICE: people with a first admission for the condition in year Y per 100,000 members
  of that group in year Y (both weighted). It is service incidence, not disease incidence: a person
  who never reaches a hospital never enters it.
- EQUITY GROUPS: patient type (PSTV08: 1 non-worker, 2 subsidised central, 3 subsidised regional,
  4 informal self-paying, 5 formal-sector employee), age band at admission, sex (PSTV05), and island
  from the member's province (PSTV09, BPS codes).
- EQUITY GAP per year: the ratio of the highest group to the lowest within a dimension, reported with
  both ends named so a reader can see which groups they are.
"""
from __future__ import annotations

import os
import hashlib
import json
import time
from pathlib import Path

import duckdb
import numpy as np
import pandas as pd

EXTRACT = Path(os.environ.get("ARC_LOCAL_DIR", "."))
OUT = Path(__file__).resolve().parent / "outputs"
GROUPS = {"ami": ["I21", "I22"], "stroke": ["I60", "I61", "I62", "I63", "I64"],
          "hf": ["I50", "I110", "I130", "I132"], "ht": ["I10", "I11", "I12", "I13", "I15"],
          "ihd": ["I20", "I21", "I22", "I23", "I24", "I25"]}
SEG = {1: "Non-worker", 2: "Subsidised, central", 3: "Subsidised, regional",
       4: "Informal self-paying", 5: "Formal-sector employee"}
AGEB = [(18, 39, "18 to 39"), (40, 54, "40 to 54"), (55, 64, "55 to 64"), (65, 74, "65 to 74"),
        (75, 200, "75 and over")]
LOG: list[tuple[str, object]] = []


def sha256(p: Path) -> str:
    h = hashlib.sha256()
    with open(p, "rb") as f:
        for b in iter(lambda: f.read(1 << 22), b""):
            h.update(b)
    return h.hexdigest()


def match(col: str, prefixes: list[str]) -> str:
    c = f"upper(replace(coalesce(CAST({col} AS VARCHAR), ''), '.', ''))"
    return "(" + " OR ".join(f"{c} LIKE '{p}%'" for p in prefixes) + ")"


ISLAND = """CASE WHEN p BETWEEN 11 AND 21 THEN 'Sumatra'
                 WHEN p BETWEEN 31 AND 36 THEN 'Java'
                 WHEN p BETWEEN 51 AND 53 THEN 'Bali and Nusa Tenggara'
                 WHEN p BETWEEN 61 AND 65 THEN 'Kalimantan'
                 WHEN p BETWEEN 71 AND 76 THEN 'Sulawesi'
                 WHEN p BETWEEN 81 AND 82 THEN 'Maluku'
                 WHEN p BETWEEN 91 AND 96 THEN 'Papua' END"""


def age_band(a):
    for lo, hi, lab in AGEB:
        if lo <= a <= hi:
            return lab
    return None


def km_at(t, e, w, grid):
    """Weighted Kaplan-Meier (as c09.km) read at the grid times."""
    order = np.argsort(t, kind="stable")
    t, e, w = np.asarray(t)[order], np.asarray(e)[order], np.asarray(w)[order]
    times = np.unique(t[e == 1])
    S, est = 1.0, {}
    for u in times:
        at = t >= u
        nw = w[at].sum()
        dw = w[at & (t == u) & (e == 1)].sum()
        S *= 1 - dw / nw if nw else 1.0
        est[u] = S
    out = []
    for g in grid:
        past = [u for u in times if u <= g]
        out.append(est[past[-1]] if past else 1.0)
    return out


def main() -> None:
    t0 = time.time()
    man = json.loads((EXTRACT / "manifest.json").read_text())
    for tb in ("fktp", "member", "fkrtl"):
        got = sha256(EXTRACT / f"{tb}.parquet")
        assert got == man["tables"][tb]["file_sha256"], f"{tb}.parquet changed since the extract manifest"
        LOG.append((f"sha256.{tb}.parquet", got))
    c = duckdb.connect()
    c.execute("SET threads=12; SET memory_limit='48GB'; SET preserve_insertion_order=false")
    fkrtl, member = (str(EXTRACT / f"{x}.parquet") for x in ("fkrtl", "member"))

    # ---- member-years with the equity groups on them (one row per person-year) ----------------
    c.execute(f"""CREATE TEMP TABLE mem AS
      WITH m AS (SELECT r.*, TRY_CAST(r.PSTV09 AS INTEGER) p FROM read_parquet('{member}') r
        QUALIFY row_number() OVER (PARTITION BY r.year, r.PSTV01 ORDER BY r.PSTV15 DESC NULLS LAST) = 1)
      SELECT y.yr AS year, CAST(m.PSTV01 AS BIGINT) PSTV01, m.PSTV15 w, m.member_status st,
             m.PSTV18 dyear, m.PSTV03 dob,
             CASE TRY_CAST(m.PSTV05 AS INTEGER) WHEN 1 THEN 'Male' WHEN 2 THEN 'Female' END sex,
             TRY_CAST(m.PSTV08 AS INTEGER) seg, {ISLAND} island
      FROM m JOIN range(2015, 2025) y(yr)
        ON y.yr BETWEEN TRY_CAST(substr(m.year, 1, 4) AS INTEGER) AND TRY_CAST(right(m.year, 4) AS INTEGER)""")
    c.execute("""CREATE TEMP TABLE death AS SELECT PSTV01, min(TRY_CAST(dyear AS INTEGER)) dyear FROM mem
                 WHERE dyear IS NOT NULL GROUP BY 1""")

    # ---- inpatient episodes (c09's rule) ------------------------------------------------------
    flags = ", ".join(f"bool_or({match('FKL15A', v)} OR {match('FKL16', v)}) AS {g}" for g, v in GROUPS.items())
    c.execute(f"""CREATE TEMP TABLE ep AS
      SELECT CAST(PSTV01 AS BIGINT) PSTV01, CAST(FKL03 AS DATE) arr, CAST(FKL04 AS DATE) dis, {flags},
        bool_or(CAST(FKL14 AS INTEGER) = 3) died, bool_and(CAST(FKL14 AS INTEGER) IN (1, 2, 5)) alive,
        max(TRY_CAST(FKL25 AS INTEGER)) hosp_prov
      FROM read_parquet('{fkrtl}')
      WHERE CAST(FKL10 AS INTEGER) = 2 AND FKL03 IS NOT NULL AND FKL04 IS NOT NULL
        AND date_diff('day', CAST(FKL03 AS DATE), CAST(FKL04 AS DATE)) BETWEEN 0 AND 365
      GROUP BY 1, 2, 3""")
    LOG.append(("episodes", c.execute("SELECT count(*) FROM ep").fetchone()[0]))
    c.execute("CREATE TEMP TABLE ipdeath AS SELECT PSTV01, min(dis) d FROM ep WHERE died GROUP BY 1")
    # the referral gate: an admission claim carrying a primary-care facility id
    c.execute(f"""CREATE TEMP TABLE gate AS
      SELECT CAST(PSTV01 AS BIGINT) PSTV01, CAST(FKL03 AS DATE) arr,
             bool_or(coalesce(CAST(FKP02 AS VARCHAR), '') <> '') via_fktp
      FROM read_parquet('{fkrtl}') WHERE CAST(FKL10 AS INTEGER) = 2 AND FKL03 IS NOT NULL GROUP BY 1, 2""")

    rows, inc_rows, trend_rows, ref_rows = [], [], [], []
    for g in GROUPS:
        c.execute(f"""CREATE OR REPLACE TEMP TABLE idx AS
          WITH f AS (SELECT *, row_number() OVER (PARTITION BY PSTV01 ORDER BY arr, dis) rn FROM ep WHERE {g})
          SELECT f.PSTV01, f.arr, f.dis, year(f.dis) y0, f.died, f.alive, f.hosp_prov,
                 date_diff('day', f.arr, f.dis) los, m.w, m.sex, m.seg, m.island,
                 date_diff('year', m.dob, f.arr) age
          FROM f JOIN mem m ON m.PSTV01 = f.PSTV01 AND m.year = year(f.dis)
          WHERE f.rn = 1 AND year(f.arr) >= 2016 AND year(f.dis) BETWEEN 2016 AND 2023
            AND date_diff('year', m.dob, f.arr) >= 18""")

        # ---- readmission after a live discharge, any cause and the same condition -------------
        c.execute(f"""CREATE OR REPLACE TEMP TABLE re AS
          SELECT i.PSTV01,
                 min(date_diff('day', i.dis, e.arr)) FILTER (WHERE e.arr > i.dis) dd_any,
                 min(date_diff('day', i.dis, e.arr)) FILTER (WHERE e.arr > i.dis AND e.{g}) dd_same
          FROM idx i LEFT JOIN ep e ON e.PSTV01 = i.PSTV01 AND e.arr > i.dis
          WHERE i.alive GROUP BY 1""")
        d = c.execute("""
          SELECT i.*, r.dd_any, r.dd_same, g.via_fktp,
                 least(coalesce(d.dyear, 9999), coalesce(year(ip.d), 9999)) dy,
                 coalesce(a.first_gap, 9999) gap
          FROM idx i
          LEFT JOIN re r USING (PSTV01)
          LEFT JOIN gate g ON g.PSTV01 = i.PSTV01 AND g.arr = i.arr
          LEFT JOIN death d USING (PSTV01)
          LEFT JOIN ipdeath ip USING (PSTV01)
          LEFT JOIN (SELECT i.PSTV01, min(m.year) first_gap FROM idx i
                       JOIN range(2017, 2025) y(yr) ON y.yr > i.y0
                       LEFT JOIN mem m ON m.PSTV01 = i.PSTV01 AND m.year = y.yr AND m.st = 'Active'
                     WHERE m.PSTV01 IS NULL GROUP BY 1) a USING (PSTV01)
        """).df()
        d["age_band"] = d["age"].map(age_band)
        d["segment"] = d["seg"].map(SEG)
        # duckdb hands back nullable columns: a missing readmission is "no readmission", and a
        # missing flag is false, never a silent NA that would drop the row from a weighted mean
        died = d["died"].fillna(False).astype(bool)
        alive = d["alive"].fillna(False).astype(bool)
        d["died"] = died
        d["alive"] = alive
        d["mort30"] = (died & (d["los"].fillna(999) <= 30)).astype(int)   # in hospital, within 30 days
        d["died_y0"] = died.astype(int)
        d["re30"] = ((d["dd_any"].fillna(10 ** 6) <= 30) & alive).astype(int)
        d["re90_same"] = ((d["dd_same"].fillna(10 ** 6) <= 90) & alive).astype(int)
        # survival time, exactly as c09
        dy = np.where(d["died"], d["y0"], d["dy"])
        keep = ~(dy < d["y0"])
        d, dy = d[keep].reset_index(drop=True), dy[keep]
        dead = (dy <= 2024) & (dy <= d["gap"].to_numpy())
        last = np.minimum(d["gap"].to_numpy() - 1, 2024)
        t = np.where(dead, dy - d["y0"].to_numpy(), last - d["y0"].to_numpy()).astype(float)
        e = dead.astype(int)
        d["_t"] = np.where(e == 1, t, t + 0.5)
        d["_e"] = e

        def block(sub, dim, lab, year=None):
            if len(sub) < 30:            # never report a cell built on fewer than 30 sampled people
                return
            w = sub["w"].to_numpy()
            s1 = km_at(sub["_t"].to_numpy(), sub["_e"].to_numpy(), w, [1])[0]
            alive_disch = sub[sub["alive"]]
            rows.append(dict(
                condition=g, dimension=dim, group=lab, year=year or "all",
                n=len(sub), weighted=float(w.sum()),
                mort30=100 * float((sub["mort30"] * w).sum() / w.sum()),
                died_year0=100 * float((sub["died_y0"] * w).sum() / w.sum()),
                surv1=100 * s1,
                re30=(100 * float((alive_disch["re30"] * alive_disch["w"]).sum()
                                  / alive_disch["w"].sum()) if len(alive_disch) >= 30 else np.nan),
                re90_same=(100 * float((alive_disch["re90_same"] * alive_disch["w"]).sum()
                                       / alive_disch["w"].sum()) if len(alive_disch) >= 30 else np.nan),
                via_fktp=100 * float((sub["via_fktp"].fillna(False).astype(bool).astype(int) * w).sum() / w.sum()),
                los_mean=float((sub["los"] * w).sum() / w.sum())))

        block(d, "all", "All patients")
        for dim, col in (("sex", "sex"), ("age", "age_band"), ("segment", "segment"), ("island", "island")):
            for lab, sub in d.groupby(col):
                block(sub, dim, lab)
        for y, sy in d.groupby("y0"):                                   # the same, year by year
            block(sy, "all", "All patients", year=int(y))
            for dim, col in (("sex", "sex"), ("age", "age_band"), ("segment", "segment"), ("island", "island")):
                for lab, sub in sy.groupby(col):
                    block(sub, dim, lab, year=int(y))

        # ---- service incidence per 100,000 members of the group, by year -----------------------
        den = c.execute("""SELECT year, sex, seg, island, sum(w) w, count(*) n FROM mem
                           WHERE st = 'Active' AND year BETWEEN 2016 AND 2023 GROUP BY 1,2,3,4""").df()
        den["segment"] = den["seg"].map(SEG)
        num = d.groupby(["y0", "sex", "segment", "island"], dropna=False)["w"].sum().reset_index()
        for dim, col in (("all", None), ("sex", "sex"), ("segment", "segment"), ("island", "island")):
            for y in range(2016, 2024):
                dsub, nsub = den[den.year == y], num[num.y0 == y]
                labs = [None] if col is None else sorted(x for x in dsub[col].dropna().unique())
                for lab in labs:
                    dd = dsub if col is None else dsub[dsub[col] == lab]
                    nn = nsub if col is None else nsub[nsub[col] == lab]
                    if dd["w"].sum() <= 0 or nn["w"].sum() <= 0:
                        continue
                    inc_rows.append(dict(condition=g, dimension=dim, group=lab or "All members",
                                         year=y, patients=float(nn["w"].sum()),
                                         members=float(dd["w"].sum()),
                                         per100k=1e5 * float(nn["w"].sum()) / float(dd["w"].sum())))
        LOG.append((f"{g}.index", len(d)))
        print(f"  {g}: {len(d)} index admissions, {time.time() - t0:.0f}s", flush=True)

    OUT.mkdir(exist_ok=True)
    R = pd.DataFrame(rows)
    R.to_csv(OUT / "cv_outcomes_strata.csv", index=False)
    I = pd.DataFrame(inc_rows)
    I.to_csv(OUT / "cv_incidence.csv", index=False)

    # ---- the equity gap each year: highest group against lowest, named --------------------------
    for src, metric in ((I, "per100k"), (R, "mort30"), (R, "surv1"), (R, "re30")):
        for (cond, dim, year), s in src[src.dimension != "all"].groupby(["condition", "dimension", "year"]):
            s = s.dropna(subset=[metric])
            if len(s) < 2:
                continue
            hi, lo = s.loc[s[metric].idxmax()], s.loc[s[metric].idxmin()]
            trend_rows.append(dict(condition=cond, dimension=dim, year=year, metric=metric,
                                   high_group=hi["group"], high=float(hi[metric]),
                                   low_group=lo["group"], low=float(lo[metric]),
                                   ratio=float(hi[metric] / lo[metric]) if lo[metric] else np.nan))
    pd.DataFrame(trend_rows).to_csv(OUT / "cv_equity_gap.csv", index=False)
    pd.DataFrame(LOG, columns=["item", "value"]).to_csv(OUT / "cv_provenance.csv", index=False)
    print(f"done in {time.time() - t0:.0f}s: {len(R)} outcome rows, {len(I)} incidence rows")


if __name__ == "__main__":
    main()
