# ============================================================
# Objective / 分析目标: 汇总分析结果为网页数据 web/data.json（全部来自 results/ 与 data/，不另行计算）
# Bundle analysis outputs into one JSON for the interactive page.
# ============================================================
import json, logging
import pandas as pd
logging.basicConfig(level=logging.INFO); log = logging.getLogger(__name__)
R = lambda f: pd.read_csv(f"results/{f}")
N = R("national_series_harmonised.csv")
nat = N[N.year >= 2012][["year", "gh_enroll", "sv_enroll_incl", "sv_enroll_moe", "hv_enroll", "vu_enroll", "tech_enroll",
                         "junior_grad", "share_sv_incl", "share_sv_moe", "transition_incl", "gravity", "tech_share",
                         "sv_ratio_st", "hv_ratio_st", "ger_higher", "ger_upper_sec", "births"]]
P = pd.read_csv("data/panel_province_2017_2024.csv")
panel = P[["region", "region4", "year", "vg_ratio_enroll", "hv_per_10k", "sv_equip_per_stu", "sv_stu_teacher",
           "ext_teacher_ratio", "sv_enroll", "gh_enroll", "hv_enroll", "sv_students", "sv_schools", "gdp_pc",
           "urban_rate", "ind2_share", "junior_grad", "pop_10k"]].copy()
panel["sv_equip_per_stu"] = panel.sv_equip_per_stu.round(0)
typ = R("typology_membership.csv")[["region", "type"]]
prof = R("typology_profiles.csv")
coef = R("drivers_fe_coefficients.csv")[["outcome", "spec", "term", "est", "lo", "hi", "p"]]
vp = R("drivers_variance_partition.csv")
rf = R("drivers_rf_importance.csv")
seg = open("results/national_segmented.txt").read()
proj_sv = R("projection_secondary_voc.csv")[["year", "scn", "sv", "sv_lo", "sv_hi", "junior", "upper_entr"]]
proj_hv = R("projection_higher_voc.csv")[["year", "scn", "hv"]]
D = dict(
    national=nat.round(4).to_dict("records"),
    lmdi=R("national_lmdi_annual.csv")[["year", "cohort", "rate", "dE"]].round(2).to_dict("records"),
    lmdi_period=R("national_lmdi_period.csv")[["period", "cohort", "rate", "net"]].round(1).to_dict("records"),
    fiscal=R("national_fiscal_parity.csv")[["year", "sv_budget_per_student", "gh_budget_per_student", "he_budget_per_student", "sv_gh", "sv_he"]].round(3).to_dict("records"),
    panel=panel.round(4).to_dict("records"),
    typology=typ.to_dict("records"), profiles=prof.round(3).to_dict("records"),
    coef=coef.round(3).to_dict("records"), varpart=vp.round(4).to_dict("records"),
    rf=rf.round(3).to_dict("records"),
    theil=R("spatial_theil.csv").round(4).to_dict("records"),
    sigma=R("spatial_sigma_cv.csv").round(4).to_dict("records"),
    moran=R("spatial_moran_global.csv").round(4).to_dict("records"),
    hv_major=R("structure_hv_major_shift.csv")[["major", "sector", "share_2017", "share_2022", "dpp", "growth"]].round(4).to_dict("records"),
    sv_major=R("structure_sv_major_shift.csv")[["major", "sector", "share_2021", "share_2024", "dpp", "growth"]].round(4).to_dict("records"),
    proj_sv=proj_sv.round(2).to_dict("records"), proj_hv=proj_hv.round(2).to_dict("records"),
    proj_summary=R("projection_summary.csv").round(4).to_dict("records")[0],
    ext=N[N.year >= 2017][["year", "sv_ext_total", "sv_teachers", "dual_teacher_share_new"]].round(3).to_dict("records"),
    quality=R("quality_national.csv").round(4).to_dict("records"),
    retention=R("quality_retention_province.csv")[["region", "year", "retention_g12"]].round(4).to_dict("records"),
    dual=R("quality_dual_deficit_2024.csv").round(3).to_dict("records"),
    progression=R("outcomes_progression.csv").round(4).to_dict("records"),
    vu_share=R("outcomes_vu_share.csv").round(4).to_dict("records"),
    wages=pd.read_csv("data/raw_manual/outcomes_progression_wages.csv").query("indicator in ['hv_start_wage','ug_start_wage','migrant_monthly_income']")[["indicator", "year", "value"]].to_dict("records"),
    henan=pd.read_csv("data/raw_manual/henan_bulletin_series.csv").drop(columns="source").to_dict("records"),
    henan_cmp=R("henan_vs_national.csv").round(4).to_dict("records"),
    henan_rank=R("henan_percentile_ranks.csv").round(4).to_dict("records"),
    henan_lmdi=R("henan_lmdi.csv")[["year", "cohort", "rate", "dE"]].round(3).to_dict("records"),
    henan_proj=R("henan_projection.csv").round(4).to_dict("records"),
    henan_summary=R("henan_summary.csv").round(4).to_dict("records")[0],
    apprentice=R("apprenticeship.csv").round(4).to_dict("records"),
)
json.dump(D, open("web/data.json", "w"), ensure_ascii=False, separators=(",", ":"), allow_nan=False) if False else None
txt = json.dumps(D, ensure_ascii=False, separators=(",", ":")).replace("NaN", "null")
open("web/data.json", "w").write(txt)
log.info("web/data.json %.1f KB", len(txt.encode()) / 1024)
