# ============================================================
# Objective / 分析目标:
#   通用解析器：把教育部多级表头 HTML 表转成 (地区 × 指标) 长表。
#   Generic parser turning MOE multi-row-header HTML tables into tidy frames.
# Key assumption / 关键假设: 数据行从首列含"总计"的行开始；表头为其上方各行。
# ============================================================
import io, re, warnings
from typing import List
import pandas as pd
warnings.filterwarnings("ignore")
# 31 个省级行政区（不含港澳台）/ 31 mainland provincial units
PROVINCES = ["北京", "天津", "河北", "山西", "内蒙古", "辽宁", "吉林", "黑龙江", "上海", "江苏", "浙江",
             "安徽", "福建", "江西", "山东", "河南", "湖北", "湖南", "广东", "广西", "海南", "重庆", "四川",
             "贵州", "云南", "西藏", "陕西", "甘肃", "青海", "宁夏", "新疆"]

def _clean(x: str) -> str:
    """去除空白与英文译名 / strip whitespace & English glosses."""
    x = str(x)
    x = re.sub(r"[\s　\xa0]+", "", x)
    x = re.sub(r"[A-Za-z][A-Za-z\-\.\,\'/:&()（）]*", "", x) if re.search(r"[一-鿿]", x) else x
    return "" if x in ("nan", "None") else x

def parse_table(path: str) -> pd.DataFrame:
    """读取最大/末张表，返回列名为合并表头的数值表 / return frame with merged headers."""
    t = open(path, encoding="utf-8", errors="ignore").read()
    dfs = pd.read_html(io.StringIO(t))
    # 选择包含"总计"且列数最多的表 / choose table holding 总计 with most columns
    cands = [d for d in dfs if d.astype(str).iloc[:, 0].str.replace(r"\s|　", "", regex=True).str.contains("总计").any()]
    d = max(cands, key=lambda x: (x.shape[1], x.shape[0])).astype(str)
    first = d.iloc[:, 0].str.replace(r"[\s　\xa0]", "", regex=True)
    start = first[first.str.contains("总计")].index[0]
    hdr = d.loc[:start - 1]
    cols: List[str] = []
    for j in range(d.shape[1]):
        parts = []
        for v in hdr.iloc[:, j]:
            c = _clean(v)
            c = c.replace("(person)", "").replace("（person）", "")
            if c and "单位" not in c and c not in parts and not c.startswith("unit") and not c.startswith("("):
                parts.append(c)
        name = "|".join(parts) or f"c{j}"
        while name in cols:  # 去重 / dedupe duplicated header text
            name += "_dup"
        cols.append(name)
    body = d.loc[start:].copy(); body.columns = cols
    body = body.rename(columns={cols[0]: "region"})
    body["region"] = body["region"].map(_clean).str.replace("：", "")
    body = body[body["region"].isin(PROVINCES + ["总计"])]
    for c in body.columns[1:]:
        body[c] = pd.to_numeric(body[c].str.replace(",", "").str.strip(), errors="coerce")
    return body.reset_index(drop=True)
