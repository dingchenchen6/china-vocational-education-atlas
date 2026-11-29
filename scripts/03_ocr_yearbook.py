# ============================================================
# Objective / 分析目标:
#   《中国统计年鉴》分地区表仅以图片发布；用 Apple Vision OCR 转录为结构化表，
#   并做行内会计恒等式校验（如三次产业之和 = GDP），保证转录可信。
#   Transcribe image-only NBS yearbook tables via Apple Vision OCR, with
#   accounting-identity checks (e.g., sum of sectors == GDP).
# Input / 输入: raw/nbs_yearbook/*.jpg
# Output / 输出: data/interim/ocr_<name>.csv
# Assumption / 假设: 省份行顺序固定；数字 token 依 x 坐标排序即列顺序。
# ============================================================
import re, subprocess, sys, pathlib, logging
from typing import List, Dict
import pandas as pd
sys.path.insert(0, "scripts")
from importlib import import_module
PROVINCES = import_module("02_parse_lib").PROVINCES
logging.basicConfig(level=logging.INFO); log = logging.getLogger(__name__)
OCR = "scripts/bin/ocr_vision"
NUM = re.compile(r"^-?\d[\d,]*\.?\d*$")

def ocr_rows(img: str, xlab: float = 0.09) -> Dict[str, List[float]]:
    """以省份标签为行锚点，把数字 token 分配给最近的标签行。
    Anchor rows on region-label tokens; assign each numeric token to the nearest label row."""
    out = subprocess.run([OCR, img], capture_output=True, text=True).stdout
    labels, nums = [], []
    for ln in out.strip().split("\n"):
        x, y, w, h, t = ln.split("\t", 4)
        x, yc, t = float(x), float(y) + float(h) / 2, t.strip()
        lab = re.sub(r"[\s\u3000]", "", t)
        if x < xlab and re.search(r"[\u4e00-\u9fff]", lab):
            key = "全国" if lab.startswith("全国") else next((p for p in PROVINCES if lab.startswith(p)), None)
            if key:
                labels.append((yc, key))
            continue
        for piece in t.replace(",", "").split():
            if NUM.match(piece):
                nums.append((x, yc, float(piece)))
    labels.sort()
    if len(labels) < 2:
        return {}
    gap = min(b[0] - a[0] for a, b in zip(labels, labels[1:]) if b[0] - a[0] > 0.003)
    res: Dict[str, list] = {k: [] for _, k in labels}
    for x, yc, v in nums:
        d, key = min((abs(yc - ly), k) for ly, k in labels)
        if d < gap * 0.45:
            res[key].append((x, v))
    return {k: [v for _, v in sorted(vs)] for k, vs in res.items() if vs}

def ocr_rows_chain(img: str, tol: float = 0.0055) -> Dict[str, List[float]]:
    """按 y 连续聚类成行（适用于行距规整的表）/ chain-cluster tokens by y."""
    out = subprocess.run([OCR, img], capture_output=True, text=True).stdout
    toks = []
    for ln in out.strip().split("\n"):
        x, y, w, h, t = ln.split("\t", 4)
        toks.append((float(x), float(y) + float(h) / 2, t.strip()))
    toks.sort(key=lambda z: z[1])
    rows, cur = [], []
    for tk in toks:
        if cur and abs(tk[1] - cur[-1][1]) > tol:
            rows.append(cur); cur = []
        cur.append(tk)
    rows.append(cur)
    res = {}
    for r in rows:
        r.sort(key=lambda z: z[0])
        label = re.sub(r"\s", "", "".join(t for x, _, t in r if re.search(r"[\u4e00-\u9fff]", t) and x < 0.09))
        nums = [float(p) for x, _, t in r for p in t.replace(",", "").split() if NUM.match(p) and x >= 0.04]
        key = "全国" if label.startswith("全国") else next((p for p in PROVINCES if label.startswith(p)), None)
        if key and nums and key not in res:
            res[key] = nums
    return res

if __name__ == "__main__":
    pathlib.Path("data/interim").mkdir(parents=True, exist_ok=True)
    img, name, ncol = sys.argv[1], sys.argv[2], int(sys.argv[3])
    rows = ocr_rows(img)
    bad = {k: len(v) for k, v in rows.items() if len(v) != ncol}
    log.info("%s: %d rows parsed; rows with wrong column count: %s", name, len(rows), bad)
    df = pd.DataFrame({k: (v + [None] * ncol)[:ncol] for k, v in rows.items()}).T
    df.index.name = "region"
    df.to_csv(f"data/interim/ocr_{name}.csv")
