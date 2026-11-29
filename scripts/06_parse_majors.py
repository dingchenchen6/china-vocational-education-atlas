# ============================================================
# Objective / 分析目标:
#   解析全国中职(分科类)与高职(分专业大类)招生/在校生结构，用于"专业—产业"结构错配分析。
#   Parse national enrollment by major category (secondary & higher TVET).
# Output / 输出: data/majors_long.csv (level, year, major, enroll, students)
# Note / 说明: 中职 2017–2020 为旧版"科类"(2010目录)，2021 起为新版"专业大类"(2021目录)，
#              跨期比较只在同一目录内进行。
# ============================================================
import io, re, warnings, logging
import pandas as pd
warnings.filterwarnings("ignore"); logging.basicConfig(level=logging.INFO); log = logging.getLogger(__name__)

def parse(path: str):
    t = open(path, encoding="utf-8", errors="ignore").read()
    d = max(pd.read_html(io.StringIO(t)), key=lambda x: x.size).astype(str)
    lab = d.iloc[:, 0].str.replace(r"[A-Za-z\s　,&.\-:：'()（）]+", "", regex=True)
    hdr = d.iloc[3:6].apply(lambda c: "".join(c)).tolist()  # 跳过合并的标题行 / skip merged title rows
    # 招生列与在校生列：取表头首次出现的位置 / locate enrollment & students columns
    ie = next(i for i, h in enumerate(hdr) if "招生" in h and i > 0)
    is_ = next((i for i, h in enumerate(hdr) if "在校" in h and i > 0), None)
    out = []
    for i, l in enumerate(lab):
        bad = re.match(r"(总计|其中|女|#|注|单位|中等职业|高职|普通专科)", l) or l in ("", "nan")
        if not bad and i >= 6 and pd.notna(pd.to_numeric(d.iloc[i, ie], errors="coerce")):
            e = pd.to_numeric(d.iloc[i, ie], errors="coerce")
            s = pd.to_numeric(d.iloc[i, is_], errors="coerce") if is_ is not None else None
            out.append((l, e, s))
    return out

rows = []
for y in range(2017, 2025):
    for lvl, key in (("中职", "nat_sv_major"), ("高职专科", "nat_hv_major")):
        try:
            for m, e, s in parse(f"raw/moe_provincial/{y}_{key}.html"):
                rows.append(dict(level=lvl, year=y, major=m, enroll=e, students=s))
        except FileNotFoundError:
            continue
df = pd.DataFrame(rows)
df.to_csv("data/majors_long.csv", index=False)
log.info("%s", df.groupby(["level", "year"]).agg(n=("major", "size"), enroll=("enroll", "sum")).to_string())
