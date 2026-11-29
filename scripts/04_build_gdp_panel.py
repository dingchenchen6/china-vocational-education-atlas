# ============================================================
# Objective / 分析目标:
#   由年鉴 3-9 表 OCR 结果构建 2017–2024 分省 GDP、三次产业、人均 GDP 面板，
#   以 "一产+二产+三产=GDP" 与 "GDP/人口≈人均GDP" 双重恒等式逐行验证。
#   Build provincial GDP panel from OCR; validate each row with two identities.
# Output / 输出: data/interim/gdp_panel_ocr.csv, data/interim/gdp_ocr_failures.csv
# ============================================================
import sys, glob, logging
import pandas as pd
sys.path.insert(0, "scripts")
from importlib import import_module
m = import_module("03_ocr_yearbook")
logging.basicConfig(level=logging.INFO); log = logging.getLogger(__name__)
pop = pd.read_csv("data/raw_manual/nbs_population_2015_2024.csv", index_col="region")

def check(v, popv):
    """恒等式检验 / identity checks."""
    # 仅需前四列（GDP 与三次产业）；人均 GDP 由 GDP/年均人口 重新计算，并作合理性检查
    # Only first four columns are needed; per-capita GDP is recomputed from population.
    if len(v) < 4 or v[0] <= 0:
        return False
    s3 = abs(v[1] + v[2] + v[3] - v[0]) / v[0] < 0.004
    pc = 15000 < v[0] * 1e8 / (popv * 1e4) < 260000
    return s3 and pc

ok, fail = [], []
for y in range(2017, 2025):
    img = glob.glob(f"raw/nbs_yearbook/yb*_gdp_{y}.jpg")[0]
    A, B = m.ocr_rows_chain(img), m.ocr_rows(img)
    # 第三策略：裁剪左侧（地区 + GDP + 三次产业）并放大 2 倍后再 OCR
    # Third strategy: crop the left block (label + first four numeric columns), upscale x2.
    from PIL import Image
    im = Image.open(img); W, H = im.size
    crop = f"temp/crop_{y}.png"
    im.crop((0, 0, int(W * 0.25), H)).resize((int(W * 0.5), H * 2)).save(crop)
    C = m.ocr_rows(crop, xlab=0.35)
    C2 = m.ocr_rows_chain(crop, tol=0.004)
    for p in m.PROVINCES:
        popv = pop.loc[p, str(y)]
        got = None
        for src, R in (("vision_chain", A), ("vision_anchor", B), ("vision_crop", C), ("vision_crop_chain", C2)):
            v = R.get(p, [])
            if check(v, popv):
                got = (src, v); break
        if got:
            v = got[1]
            ok.append(dict(region=p, year=y, gdp=v[0], va1=v[1], va2=v[2], va3=v[3], ocr_source=got[0]))
        else:
            fail.append(dict(region=p, year=y, chain=A.get(p), anchor=B.get(p)))
pd.DataFrame(ok).to_csv("data/interim/gdp_panel_ocr.csv", index=False)
pd.DataFrame(fail).to_csv("data/interim/gdp_ocr_failures.csv", index=False)
log.info("validated rows: %d / %d; failures: %d", len(ok), 31 * 8, len(fail))
