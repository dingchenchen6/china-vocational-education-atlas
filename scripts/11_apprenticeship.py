# ============================================================
# Objective / 分析目标:
#   从教育部分省中职学生表提取“现代学徒制”在校生（2021–2024），衡量工学结合、
#   校企双主体育人这一教学组织形式的覆盖面。
#   Extract modern-apprenticeship enrolment (2021–2024) as a pedagogy indicator.
# Input / 输入: raw/moe_provincial/{2021..2024}_prov_sec_voc_students.html
# Output / 输出: results/apprenticeship.csv（省份 × 年份）
# ============================================================
import sys, logging
import pandas as pd
sys.path.insert(0, "scripts")
from importlib import import_module
lib = import_module("02_parse_lib")
logging.basicConfig(level=logging.INFO); log = logging.getLogger(__name__)
rows = []
for y in range(2021, 2025):
    d = lib.parse_table(f"raw/moe_provincial/{y}_prov_sec_voc_students.html").set_index("region")
    stu = d[[c for c in d.columns if c.startswith("在校学生数")][0]]
    app = d[[c for c in d.columns if "现代学徒制" in c][0]]
    for r in d.index:
        rows.append(dict(region=r, year=y, students=stu[r], apprentice=app[r], share=app[r] / stu[r]))
A = pd.DataFrame(rows)
A.to_csv("results/apprenticeship.csv", index=False)
nat = A[A.region == "总计"]; hn = A[A.region == "河南"]
log.info("national share: %s", nat[["year", "apprentice", "share"]].round(4).to_dict("records"))
log.info("henan share: %s", hn[["year", "apprentice", "share"]].round(4).to_dict("records"))
p24 = A[(A.year == 2024) & (A.region != "总计")].sort_values("share", ascending=False)
log.info("top5 2024: %s", p24.head(5)[["region", "share"]].round(4).to_dict("records"))
log.info("n provinces <1%%: %d", (p24.share < 0.01).sum())
