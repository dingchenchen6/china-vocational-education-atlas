# ============================================================
# Objective / 分析目标: 将 Markdown 研究报告转为排版规范的 Word（宋体正文/黑体标题、三线表、内嵌图件）
# Build the Word manuscript from Markdown with Chinese typography and three-line tables.
# Input / 输入: manuscript/*.md, figures/png/*.png
# Output / 输出: manuscript/*.docx
# ============================================================
import re, subprocess, pathlib, logging
from docx import Document
from docx.shared import Pt, Cm
from docx.oxml.ns import qn
from docx.oxml import OxmlElement
logging.basicConfig(level=logging.INFO); log = logging.getLogger(__name__)
MD = pathlib.Path("manuscript/中国职业教育时空格局驱动机制与发展路径_研究报告.md")
OUT = MD.with_suffix(".docx"); TMP = pathlib.Path("temp/build.md"); REF = pathlib.Path("temp/reference.docx")
FIG = {1: "Fig1_national_dynamics", 2: "Fig2_spatial_maps", 3: "Fig3_inequality_convergence", 4: "Fig4_drivers",
       5: "Fig5_structural_problems", 6: "Fig6_demographic_projection", 7: "Fig7_typology",
       8: "Fig8_teaching_quality", 9: "Fig9_progression_wages", 10: "Fig10_henan"}

# 1) 在每条图注前插入对应图片 / insert figure image before each legend
s = MD.read_text()
def add_img(m):
    k = int(m.group(1))
    return f"![](figures/png/{FIG[k]}.png){{width=16cm}}\n\n**图 {k} |"
s = re.sub(r"\*\*图 (\d+) \|", add_img, s)
TMP.write_text(s)

# 2) 参考样式文档 / reference docx with Chinese fonts
ref = subprocess.run(["pandoc", "-o", str(REF), "--print-default-data-file", "reference.docx"], capture_output=True)
d = Document(REF)
def set_font(style, east, west, size=None, bold=None):
    st = d.styles[style]; st.font.name = west
    rpr = st.element.get_or_add_rPr(); rf = rpr.find(qn("w:rFonts"))
    if rf is None:
        rf = OxmlElement("w:rFonts"); rpr.append(rf)
    for a in ("w:ascii", "w:hAnsi"): rf.set(qn(a), west)
    rf.set(qn("w:eastAsia"), east)
    if size: st.font.size = Pt(size)
    if bold is not None: st.font.bold = bold
for stl in ("Normal", "Body Text", "First Paragraph", "Compact"):
    try: set_font(stl, "SimSun", "Times New Roman", 10.5)
    except KeyError: pass
for stl, sz in (("Title", 18), ("Subtitle", 13), ("Heading 1", 15), ("Heading 2", 13), ("Heading 3", 11.5)):
    set_font(stl, "SimHei", "Arial", sz, True)
for stl in ("Title", "Subtitle", "Heading 1", "Heading 2", "Heading 3"):
    d.styles[stl].font.color.rgb = None
d.save(REF)

# 3) pandoc 转换 / convert
subprocess.run(["pandoc", str(TMP), "-o", str(OUT), "--reference-doc", str(REF), "--resource-path", ".",
                "-f", "markdown+tex_math_dollars", "--mathml"], check=True)

# 4) 后处理：三线表、页边距、首行缩进 / post-process
doc = Document(OUT)
for sec in doc.sections:
    sec.left_margin = sec.right_margin = Cm(2.5); sec.top_margin = sec.bottom_margin = Cm(2.5)
def border(cell, **kw):
    tcPr = cell._tc.get_or_add_tcPr(); b = tcPr.find(qn("w:tcBorders"))
    if b is None:
        b = OxmlElement("w:tcBorders"); tcPr.append(b)
    for edge, val in kw.items():
        e = OxmlElement(f"w:{edge}"); e.set(qn("w:val"), "single" if val else "nil")
        if val: e.set(qn("w:sz"), str(val)); e.set(qn("w:color"), "000000")
        b.append(e)
for t in doc.tables:
    t.style = doc.styles["Table"] if "Table" in [s.name for s in doc.styles] else t.style
    n = len(t.rows)
    for i, row in enumerate(t.rows):
        for c in row.cells:
            border(c, top=12 if i == 0 else 0, bottom=12 if i == n - 1 else (6 if i == 0 else 0), left=0, right=0)
            for p in c.paragraphs:
                for r in p.runs: r.font.size = Pt(9)
for p in doc.paragraphs:
    if p.style.name in ("Body Text", "First Paragraph") and p.text and not p.text.startswith(("［", "图")):
        p.paragraph_format.first_line_indent = Pt(21)
        p.paragraph_format.line_spacing = 1.35
doc.save(OUT)
log.info("written %s", OUT)
