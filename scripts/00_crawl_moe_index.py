# ============================================================
# Scientific question / 科学问题:
#   为获取职业教育分省时空面板，定位教育部"教育统计数据"中各年度分地区表格。
#   Locate provincial (gedi) and national (quanguo) MOE statistical tables per year.
# Input / 输入: http://www.moe.gov.cn/jyb_sjzl/moe_560/<year>/
# Output / 输出: raw/moe_provincial/table_index.csv (year, scope, title, url)
# Assumption / 假设: 栏目分页为 index.html, index_1.html ...
# ============================================================
import csv, re, subprocess, time, logging
logging.basicConfig(level=logging.INFO)
log = logging.getLogger(__name__)
BASE = "http://www.moe.gov.cn/jyb_sjzl/moe_560/"
YEARS = {"2024": "2024", "2023": "2023", "2022": "2022", "2021": "2021", "2020": "2020",
         "2019": "jytjsj_2019", "2018": "jytjsj_2018", "2017": "jytjsj_2017",
         "2016": "jytjsj_2016", "2015": "jytjsj_2015", "2014": "jytjsj_2014",
         "2013": "s8492", "2012": "s7567"}

def get(url: str) -> str:
    """下载页面 / fetch page text."""
    r = subprocess.run(["curl", "-s", "-m", "25", "-A", "Mozilla/5.0", url], capture_output=True)
    return r.stdout.decode("utf-8", errors="ignore")

rows = []
for yr, d in YEARS.items():
    root = BASE + d + "/"
    top = get(root)
    subs = re.findall(r'href="\./([a-z]+/)"', top) or [""]
    for s in sorted(set(subs)):
        for i in range(0, 15):  # 分页 / pagination
            u = root + s + ("index.html" if i == 0 else f"index_{i}.html")
            t = get(u)
            items = re.findall(r'href="(\./[^"]+\.html?)"[^>]*>\s*([^<]{2,80})<', t)
            if not items:
                break
            for h, title in items:
                rows.append([yr, s.strip("/") or "root", title.strip(), root + s + h[2:]])
            time.sleep(0.3)
    log.info("%s done, cumulative %d", yr, len(rows))
with open("raw/moe_provincial/table_index.csv", "w", newline="") as f:
    w = csv.writer(f); w.writerow(["year", "scope", "title", "url"]); w.writerows(rows)
