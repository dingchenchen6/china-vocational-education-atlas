# ============================================================
# Objective / 分析目标:
#   下载 2017–2024 年教育部分省与全国职业教育相关统计表（HTML 原件留存，可追溯）。
#   Download provincial & national MOE tables relevant to TVET; keep raw HTML for provenance.
# Input / 输入: raw/moe_provincial/table_index.csv
# Output / 输出: raw/moe_provincial/<year>_<key>.html + downloaded_manifest.csv
# ============================================================
import csv, re, subprocess, time, pathlib, logging
logging.basicConfig(level=logging.INFO); log = logging.getLogger(__name__)
OUT = pathlib.Path("raw/moe_provincial")
# 键名 → (范围, 标题正则) / key → (scope regex, title regex)
TARGETS = {
    "prov_sec_voc_students": (r"gedi|gd", r"^中等职业学校[（(]机构[）)]学生数"),
    "prov_sec_voc_schools": (r"gedi|gd", r"^中等职业学校[（(]机构[）)]数"),
    "prov_sec_voc_staff": (r"gedi|gd", r"^中等职业学校[（(]机构[）)]教职工数"),
    "prov_sec_voc_assets": (r"gedi|gd", r"^中等职业学校[（(]机构[）)]资产情况[（(]学校产权"),
    "prov_gen_high_students": (r"gedi|gd", r"^普通高中(教育)?学生数"),
    "prov_higher_voc_students": (r"gedi|gd", r"^(高等教育)?(职业本专科|普通本专科|普通本、专科)学生数"),
    "prov_higher_schools": (r"gedi|gd", r"^高等教育学校[（(]机构[）)]数"),
    "prov_junior_students": (r"gedi|gd", r"^初中(教育)?学生数"),
    "prov_sv_teacher_qual": (r"gedi|gd", r"^中等职业学校[（(]机构[）)]专任教师专业技术职务"),
    "nat_progression": (r"quanguo|qg", r"各级普通学校毕业生升学率"),
    "nat_hv_major": (r"quanguo|qg", r"^(普通专科|高职[（(]专科[）)])分专业大类学生数"),
    "nat_sv_major": (r"quanguo|qg", r"^中等职业(学校[（(]机构[）)]|教育)学生分科类情况([（(]总计[）)])?$"),
    "nat_hs_composition": (r"quanguo|qg", r"高中阶段学生数的构成|高中阶段教育学生"),
}
rows = list(csv.DictReader(open(OUT / "table_index.csv")))
man = []
for r in rows:
    for key, (sc, pat) in TARGETS.items():
        if re.search(sc, r["scope"]) and re.search(pat, r["title"]) and "成人" not in r["title"] and "网络" not in r["title"]:
            fn = OUT / f"{r['year']}_{key}.html"
            if fn.exists():  # 同年同键只取第一张 / first match only
                continue
            subprocess.run(["curl", "-s", "-m", "30", "-A", "Mozilla/5.0", "-o", str(fn), r["url"]])
            man.append([r["year"], key, r["title"], r["url"], fn.stat().st_size])
            time.sleep(0.4)
with open(OUT / "downloaded_manifest.csv", "a", newline="") as f:
    w = csv.writer(f); w.writerow(["year", "key", "title", "url", "bytes"]); w.writerows(man)
log.info("downloaded %d tables", len(man))
