"""Provincial distribution of poliovirus detections and SIAs of ONE country, drawn by make_polio_timeline.   Author: Gorgui Ba Toure

One row per province, one dot per virus detection (coloured by virus type, placed on its onset date) and one vertical line per round start
(coloured by vaccine: bOPV, nOPV2, nOPV2 + bOPV). The dots come from the dataset polio_viruses and the lines from the admin data, both read
through the engine, so the figures are the catalogue's. Aggregated only: provinces, no district, EPID or coordinate.
Needs matplotlib. Nothing is drawn from memory.
"""
import io
import re
import unicodedata


class TimelineError(Exception):
    pass


VIRUS_COLORS = {  # the colours of the dashboard figure
    "cVDPV2": "#3dae8f", "VDPV2": "#9b30e8", "aVDPV2": "#c4c4c4", "cVDPV1": "#e8629f", "VDPV1": "#f0a3c6",
    "cVDPV3": "#b23ab0", "VDPV3": "#a812a8", "WPV1": "#d94a2b"}
EXTRA = ["#7a7a7a", "#2f6db5", "#8c6d31"]
VACCINE_COLORS = {"bOPV": "#f5b324", "nOPV2": "#1f77b4", "nOPV2_bOPV": "#4cae2b"}
INK, MUTED, GRID = "#1d2530", "#5b6675", "#ebeef2"


def _key(s):
    s = unicodedata.normalize("NFKD", str(s)).encode("ascii", "ignore").decode().upper()
    return re.sub(r"[^A-Z0-9]+", "", s)


def _vclass(v):
    v = str(v).lower()
    has2, hasb = "nopv2" in v, "bopv" in v
    return "nOPV2_bOPV" if (has2 and hasb) else ("nOPV2" if has2 else ("bOPV" if hasb else None))


def render_timeline(eng, country, from_month="2023-01", to_month=None, serotype=None, provinces=None, title=None):
    """PNG bytes and an info dict. `country` as written in the data (upper case); `serotype` 'Type 1' / 'Type 2' / 'Type 3' keeps those viruses."""
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    import pandas as pd
    from matplotlib.lines import Line2D

    if not country:
        raise TimelineError("give the country")
    ck = _key(country)
    v, _ = eng.load("polio_viruses")
    v = v[v["country"].map(_key) == ck].copy()
    if serotype and "serotype" in v.columns:
        v = v[v["serotype"].astype(str).str.lower() == str(serotype).lower()]
    if provinces:
        want = {_key(p) for p in provinces}
        v = v[v["province"].map(_key).isin(want)]
    v["date"] = pd.to_datetime(v["onset_date"], errors="coerce")
    lo = pd.Timestamp(from_month + "-01") if from_month else v["date"].min()
    hi = (pd.Timestamp(to_month + "-01") + pd.offsets.MonthEnd(0)) if to_month else v["date"].max()
    v = v[(v["date"] >= lo) & (v["date"] <= hi)]
    if v.empty:
        raise TimelineError("no virus detection for %s in this period" % country)
    v = v.loc[v.index.repeat(v["detections"].astype(int))]   # one dot per detection

    a, _ = eng.load("admin")
    a = a[a["Country"].map(_key) == ck].copy()
    a["date"] = pd.to_datetime(a["SIA_date"], errors="coerce")
    a["cls"] = a["Vaccine_type"].map(_vclass)
    a = a[a["date"].notna() & a["cls"].notna() & (a["Vaccine_type"].astype(str) != "MR") & (a["date"] >= lo) & (a["date"] <= hi)]

    prov = sorted(v["province"].dropna().unique())
    pos = {p: i for i, p in enumerate(prov)}
    pk = {_key(p): p for p in prov}
    a["prov"] = a["Province"].map(lambda s: pk.get(_key(s)))
    a = a[a["prov"].notna()].drop_duplicates(["prov", "date", "cls"])

    fig, ax = plt.subplots(figsize=(15, max(3.2, 0.36 * len(prov) + 2.2)), dpi=150)
    # year bands: a light grey band on every other year, a darker line on 1 January, and the year with its number of detections above the plot
    for yr in range(lo.year, hi.year + 1):
        y0, y1 = max(pd.Timestamp(yr, 1, 1), lo), min(pd.Timestamp(yr, 12, 31), hi)
        if (yr - lo.year) % 2 == 0:
            ax.axvspan(y0 - pd.Timedelta(days=12) if yr == lo.year else y0, y1 + pd.Timedelta(days=12) if yr == hi.year else y1, color="#f4f6f9", zorder=0, linewidth=0)
        if yr > lo.year:
            ax.axvline(pd.Timestamp(yr, 1, 1), color="#9aa5b4", linewidth=1.1, zorder=1)
        n_yr = int((v["date"].dt.year == yr).sum())
        ax.text(y0 + (y1 - y0) / 2, 1.012, "%d (n=%d)" % (yr, n_yr), transform=ax.get_xaxis_transform(), ha="center", va="bottom", color=INK, fontsize=11, fontweight="bold")
    for _, r in a.iterrows():
        y = pos[r["prov"]]
        ax.plot([r["date"], r["date"]], [y - 0.38, y + 0.38], color=VACCINE_COLORS[r["cls"]], linewidth=1.6, solid_capstyle="butt", zorder=2)
    others = sorted(set(v["virus"]) - set(VIRUS_COLORS))
    viruses = [x for x in VIRUS_COLORS if x in set(v["virus"])] + others
    colors = dict(VIRUS_COLORS)
    for i, x in enumerate(others):
        colors[x] = EXTRA[i % len(EXTRA)]
    for x in viruses:
        d = v[v["virus"] == x]
        ax.scatter(d["date"], d["province"].map(pos), s=62, color=colors[x], alpha=0.88, edgecolors="none", zorder=3)
    ax.set_yticks(range(len(prov)))
    ax.set_yticklabels(prov, fontsize=9.5, color=MUTED)
    ax.set_ylim(len(prov) - 0.4, -0.6)
    months = pd.date_range(lo.replace(day=1), hi, freq="MS")
    step = 1 if len(months) <= 40 else (2 if len(months) <= 80 else 3)
    ax.set_xticks(months[::step])
    ax.set_xticklabels([m.strftime("%b %Y") for m in months[::step]], rotation=45, ha="right", fontsize=8.5, color=MUTED)
    ax.set_xlim(lo - pd.Timedelta(days=12), hi + pd.Timedelta(days=12))
    ax.grid(True, color=GRID, linewidth=0.8)
    ax.set_axisbelow(True)
    for s in ax.spines.values():
        s.set_visible(False)
    ax.tick_params(length=0)
    ax.set_xlabel("Month-Year", color=INK, fontsize=11)
    ax.set_ylabel("Province", color=INK, fontsize=11)
    handles = [Line2D([0], [0], marker="o", linestyle="", color=colors[x], markersize=8, label=x) for x in viruses]
    handles += [Line2D([0], [0], color=VACCINE_COLORS[k], linewidth=2, label=k) for k in VACCINE_COLORS if k in set(a["cls"])]
    ax.legend(handles=handles, title="Legend", loc="center left", bbox_to_anchor=(1.01, 0.5), frameon=False, labelcolor=INK, title_fontsize=11, fontsize=9.5)
    sero = (" · " + serotype) if serotype else ""
    ttl = title or "Provincial distribution of poliovirus detections and SIAs implemented, %s%s" % (country.title(), sero)
    ax.set_title(ttl, loc="left", color=INK, fontsize=12.5, pad=46)
    ax.text(0, 1.055, "Dots: detections by onset date (line list). Lines: round start by province (admin data). Detections: %d · rounds drawn: %d" % (len(v), len(a)),
            transform=ax.transAxes, color=MUTED, fontsize=9)
    fig.tight_layout()
    buf = io.BytesIO()
    fig.savefig(buf, format="png", facecolor="white")
    plt.close(fig)
    info = {"country": country, "from": str(lo.date()), "to": str(hi.date()), "detections": int(len(v)), "provinces": len(prov), "round_lines": int(len(a)),
            "viruses": {x: int((v["virus"] == x).sum()) for x in viruses}}
    return buf.getvalue(), info
