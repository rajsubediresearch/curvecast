# Cuts the 42 test series out of the public files collected in github.com/rajsubediresearch/epi-modeling-datasets
#   python extract.py <folder of epi-modeling-datasets> data
# Rules fixed beforehand: weekly counts, the largest places not used before, incomplete newest weeks dropped.
import sys, glob
import pandas as pd

SRC, OUT = sys.argv[1] + "/", sys.argv[2]
D, L = SRC + "datasets/", SRC + "data_large/surveillance/"

def save(w, name, drop=0):
    w = w.sort_index()
    w = w[w.notna().any(axis=1).cumsum() > 0].asfreq("7D")
    if drop: w = w.iloc[:-drop]
    w.index.name = "date"
    w.to_csv(f"{OUT}/{name}.csv")

def top(w, k, skip=()):
    w = w[[c for c in w if not any(s == c or (len(s) > 3 and s in c) for s in skip)]]
    return w[w.sum().sort_values(ascending=False).index[:k]]

def week_end(year, week):      # Saturday that ends an MMWR week
    jan4 = pd.Timestamp(int(year), 1, 4)
    return jan4 - pd.Timedelta(days=(jan4.weekday() + 1) % 7) + pd.Timedelta(days=7 * int(week) - 1)

a = pd.read_csv(D + "forecast_hubs/cdc_flusight_targets/target-hospital-admissions.csv", parse_dates=["date"])
save(top(a.pivot_table(index="date", columns="location_name", values="value"), 6, ("US", "California", "New York", "Florida", "Georgia")), "flu_states")

c = "Total Pediatric RSV Admissions"
n = pd.read_csv(glob.glob(D + "surveillance/cdc_nhsn_hrd/*.csv")[0], usecols=["Week Ending Date", "Geographic aggregation", c], parse_dates=["Week Ending Date"])
w = n[n["Geographic aggregation"].str.len() == 2].pivot_table(index="Week Ending Date", columns="Geographic aggregation", values=c)
save(top(w[w.index >= "2024-11-02"], 6), "rsv_states")

x = pd.concat(k[k["Reporting Area"] == "US RESIDENTS"] for k in pd.read_csv(glob.glob(L + "cdc_nndss_weekly/*.csv")[0], dtype=str, chunksize=400000,
              usecols=["Reporting Area", "Current MMWR Year", "MMWR WEEK", "Label", "Current week"]))
x["v"] = pd.to_numeric(x["Current week"], errors="coerce")
x["date"] = [week_end(y, k) for y, k in zip(x["Current MMWR Year"], x["MMWR WEEK"])]
w = x.pivot_table(index="date", columns="Label", values="v", aggfunc="max")
save(top(w.loc[:, w.notna().mean() > 0.9], 6, ("Measles", "Dengue")), "nndss_us", 2)

a = pd.read_csv(L + "who_covid19_global/WHO-COVID-19-global-data.csv", parse_dates=["Date_reported"], keep_default_na=False, na_values=[""])
save(top(a.pivot_table(index="Date_reported", columns="Country", values="New_cases").loc[:"2023-08-01"], 6,
         ("United States", "India", "United Kingdom", "Brazil", "Nepal", "China")), "covid_world")

f = pd.read_csv(glob.glob(L + "who_flunet/*.csv")[0], usecols=["HEMISPHERE", "COUNTRY_AREA_TERRITORY", "ISO_WEEKSTARTDATE", "INF_ALL"], parse_dates=["ISO_WEEKSTARTDATE"])
f = f[f.ISO_WEEKSTARTDATE >= "2022-01-01"]
half = []
for h in ("NH", "SH"):
    w = f[f.HEMISPHERE == h].pivot_table(index="ISO_WEEKSTARTDATE", columns="COUNTRY_AREA_TERRITORY", values="INF_ALL", aggfunc="sum")
    half.append(top(w.loc[:, w.notna().mean() > 0.9], 3, ("United States",)))
save(pd.concat(half, axis=1), "flunet", 2)

d = pd.read_csv(glob.glob(D + "mortality/cdc_provisional_resp_deaths/*.csv")[0])
d = d[d.Group == "By Week"].assign(date=lambda t: pd.to_datetime(t["End Date"]))
save(top(d.pivot_table(index="date", columns="State", values="Pneumonia Deaths"), 6, ("United States",)), "pneumonia_deaths", 5)

m = pd.read_csv(D + "outbreaks/owid_mpox/owid-monkeypox-data.csv", parse_dates=["date"])
w = m[~m.iso_code.str.startswith("OWID", na=True)].pivot_table(index="date", columns="location", values="new_cases").resample("W-SAT").sum(min_count=1)
save(top(w.fillna(0), 6, ("United States", "Brazil", "Spain", "United Kingdom")), "mpox", 1)
