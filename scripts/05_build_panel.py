# ============================================================
# Scientific question / 科学问题:
#   中国职业教育的规模、结构与办学条件在省际如何分化？其背后的经济—人口驱动是什么？
#   How do the scale, structure and resources of TVET diverge across provinces?
# Objective / 分析目标: 构建 31 省 × 2017–2024 平衡面板（口径：教育部系统，不含技工学校）
# Input / 输入: raw/moe_provincial/*.html; data/interim/gdp_panel.csv;
#               data/interim/ocr_C02-06.csv (城镇化); data/raw_manual/nbs_population_2015_2024.csv
# Output / 输出: data/panel_province_2017_2024.csv; data/national_moe_tables_2017_2024.csv
# Key assumptions / 关键假设:
#   1) 2017–2020"普通本专科"表与 2021+"职业本专科"表中的"专科"均为高职(专科)层次，口径可比；
#   2) 招生数不含五年制高职转入专科（已与公报核对）。
# Packages / 主要包: pandas
# ============================================================
import re, sys, logging
from typing import List, Optional
import pandas as pd
sys.path.insert(0, "scripts")
from importlib import import_module
lib = import_module("02_parse_lib")
logging.basicConfig(level=logging.INFO); log = logging.getLogger(__name__)
RAW = "raw/moe_provincial/{y}_{k}.html"
YEARS = range(2017, 2025)

def col(df: pd.DataFrame, pat: str, after: Optional[str] = None, nth: int = 0) -> pd.Series:
    """按表头正则选列；after 指定须位于某表头之后 / select column by header regex."""
    cols: List[str] = list(df.columns)
    start = 0
    if after:
        start = next(i for i, c in enumerate(cols) if re.search(after, c)) + 0
    # 跳过首列"地区"合并表头（其文本包含全部列名）/ skip merged first header
    hits = [c for c in cols[start:] if re.search(pat, c) and not c.startswith("地区") and c != "region"]
    if len(hits) <= nth:
        raise KeyError(f"{pat} not found after {after}: {cols}")
    return df.set_index("region")[hits[nth]]

rows = []
for y in YEARS:
    sv = lib.parse_table(RAW.format(y=y, k="prov_sec_voc_students"))
    gh = lib.parse_table(RAW.format(y=y, k="prov_gen_high_students"))
    hv = lib.parse_table(RAW.format(y=y, k="prov_higher_voc_students"))
    sc = lib.parse_table(RAW.format(y=y, k="prov_sec_voc_schools"))
    st = lib.parse_table(RAW.format(y=y, k="prov_sec_voc_staff"))
    asn = lib.parse_table(RAW.format(y=y, k="prov_sec_voc_assets"))
    jr = lib.parse_table(RAW.format(y=y, k="prov_junior_students"))
    tq = lib.parse_table(RAW.format(y=y, k="prov_sv_teacher_qual"))
    hv_cols = list(hv.columns)
    i_en = next(i for i, c in enumerate(hv_cols) if c.startswith("招生数"))
    i_st = next(i for i, c in enumerate(hv_cols) if c.startswith("在校生数"))
    i_gr = next(i for i, c in enumerate(hv_cols) if c.startswith("毕"))
    pick = lambda a, b, key: hv.set_index("region")[next(c for c in hv_cols[a:b] if re.search(key, c))]
    d = pd.DataFrame({
        "sv_grad": col(sv, r"^毕业生数"),
        "sv_enroll": col(sv, r"^招生数"),
        "sv_students": col(sv, r"^在校学生数"),
        "gh_enroll": col(gh, r"^招生数"),
        "gh_students": col(gh, r"^在校生数"),
        "hv_grad": pick(i_gr, i_en, r"专科"),
        "hv_enroll": pick(i_en, i_st, r"专科"),
        "hv_students": pick(i_st, len(hv_cols), r"专科"),
        "sv_schools": col(sc, r"^中等职业学校"),
        "sv_private_schools": col(sc, r"民办"),
        "sv_teachers": col(st, r"专任教师"),
        "sv_ext_teachers": col(st, r"校外教师"),
        # 2021 年起"行业导师"单列；与"校外教师"合并以与 2017–2020"聘请校外教师"口径近似可比
        # From 2021 industry mentors are listed separately; sum for comparability.
        "sv_industry_mentors": col(st, r"行业导师") if any("行业导师" in c for c in st.columns) else 0,
        "sv_fixed_assets_10k": col(asn, r"固定资产"),
        "sv_equip_10k": col(asn, r"仪器设备"),
        "junior_grad": col(jr, r"^毕业生数"),
        # 教学质量 / teaching-quality indicators
        "sv_grad_cert": col(sv, r"(获得职业资格证书|#职业类证书)"),          # 2017–20 职业资格证书；2021+ 职业类证书（口径变化）
        "sv_g1": col(sv, r"一年级"), "sv_g2": col(sv, r"二年级"), "sv_g3": col(sv, r"三年级"),
        "tq_total": col(tq, r"^合计"), "tq_senior": col(tq, r"副高级") + col(tq, r"正高级"),
        "tq_untitled": col(tq, r"未定职级"),
        "tq_postgrad": col(tq, r"^按学历分\|博士研究生$") + col(tq, r"^按学历分\|硕士研究生$"),
        "tq_subbachelor": col(tq, r"^按学历分\|专科$") + col(tq, r"^按学历分\|高中阶段及以下$"),
    })
    # 职业本科仅 2021 年后有独立统计 / vocational bachelor only from 2021 tables
    d["vu_enroll"] = pick(i_en, i_st, r"本科") if y >= 2021 else float("nan")
    d["vu_students"] = pick(i_st, len(hv_cols), r"本科") if y >= 2021 else float("nan")
    d["year"] = y
    rows.append(d.reset_index())
P = pd.concat(rows, ignore_index=True)
nat = P[P.region == "总计"].drop(columns="region").set_index("year")
nat.to_csv("data/national_moe_tables_2017_2024.csv")
P = P[P.region != "总计"].copy()

# ---- 协变量 / covariates ----
pop = pd.read_csv("data/raw_manual/nbs_population_2015_2024.csv").melt("region", var_name="year", value_name="pop_10k")
pop["year"] = pop.year.astype(int)
urb = pd.read_csv("data/interim/ocr_C02-06.csv")
urb.columns = ["region"] + [str(v) for v in range(2015, 2025)]
urb = urb.melt("region", var_name="year", value_name="urban_rate"); urb["year"] = urb.year.astype(int)
# OCR 丢失小数点的 4 个单元（如 7351→73.51），经图片人工核对后还原 / restore lost decimal points
urb.loc[urb.urban_rate > 100, "urban_rate"] = urb.loc[urb.urban_rate > 100, "urban_rate"] / 100
gdp = pd.read_csv("data/interim/gdp_panel.csv")[["region", "year", "gdp", "va1", "va2", "va3"]]
P = P.merge(pop, on=["region", "year"]).merge(urb, on=["region", "year"]).merge(gdp, on=["region", "year"])
assert len(P) == 31 * 8, len(P)

# ---- 派生指标 / derived indicators ----
P["vg_ratio_enroll"] = P.sv_enroll / (P.sv_enroll + P.gh_enroll)           # 职普招生比(中职份额)
P["sv_transition"] = P.sv_enroll / P.junior_grad                               # 初中毕业生进入中职比例(近似)
P["hv_per_10k"] = P.hv_students / P.pop_10k                                    # 每万人高职在校生
P["sv_per_10k"] = P.sv_students / P.pop_10k
P["sv_stu_teacher"] = P.sv_students / P.sv_teachers                           # 生师比(粗)
P["sv_equip_per_stu"] = P.sv_equip_10k * 1e4 / P.sv_students                   # 生均仪器设备值(元)
P["sv_school_size"] = P.sv_students / P.sv_schools
P["sv_private_share"] = P.sv_private_schools / P.sv_schools
P["sv_ext_total"] = P.sv_ext_teachers + P.sv_industry_mentors.fillna(0)
P["ext_teacher_ratio"] = P.sv_ext_total / P.sv_teachers                    # 校外(行业)教师/专任教师
P["cert_rate"] = P.sv_grad_cert / P.sv_grad
P["senior_share"] = P.tq_senior / P.tq_total
P["untitled_share"] = P.tq_untitled / P.tq_total
P["postgrad_share"] = P.tq_postgrad / P.tq_total
# 年级巩固率：t 年二年级 / (t-1) 年一年级（流失代理指标）/ grade-progression retention proxy
P = P.sort_values(["region", "year"])
P["retention_g12"] = P.sv_g2 / P.groupby("region").sv_g1.shift(1)
P["retention_g23"] = P.sv_g3 / P.groupby("region").sv_g2.shift(1)
P["gdp_pc"] = P.gdp * 1e8 / (P.pop_10k * 1e4)                                  # 元/人(年末人口近似)
P["ind2_share"] = P.va2 / P.gdp * 100
P["ind3_share"] = P.va3 / P.gdp * 100
REGION4 = {"东部": ["北京", "天津", "河北", "上海", "江苏", "浙江", "福建", "山东", "广东", "海南"],
           "中部": ["山西", "安徽", "江西", "河南", "湖北", "湖南"],
           "西部": ["内蒙古", "广西", "重庆", "四川", "贵州", "云南", "西藏", "陕西", "甘肃", "青海", "宁夏", "新疆"],
           "东北": ["辽宁", "吉林", "黑龙江"]}
P["region4"] = P.region.map({p: k for k, v in REGION4.items() for p in v})
P.to_csv("data/panel_province_2017_2024.csv", index=False)
log.info("panel: %s; national rows: %s", P.shape, nat.shape)
print(nat[["sv_enroll", "sv_students", "gh_enroll", "hv_enroll", "hv_students", "vu_enroll", "sv_schools", "junior_grad"]].round(0))
