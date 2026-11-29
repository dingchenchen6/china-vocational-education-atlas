# ============================================================
# Objective / 分析目标: 将模板与数据、底图路径内联，生成可离线打开的单文件网页
# Inline data + geometry into the template → web/index.html (standalone) & web/artifact.html (fragment).
# ============================================================
import pathlib, logging
logging.basicConfig(level=logging.INFO); log = logging.getLogger(__name__)
T = pathlib.Path("web/src/template_paper.html").read_text()
data = pathlib.Path("web/data.json").read_text().replace("</", "<\\/")
geo = pathlib.Path("web/geo_paths.json").read_text().replace("</", "<\\/")
frag = T.replace("/*__DATA__*/", data).replace("/*__GEO__*/", geo)
pathlib.Path("web/artifact.html").write_text(frag)
head_end = frag.index("</style>") + len("</style>")
full = ("<!doctype html>\n<html lang=\"zh-CN\">\n<head>\n<meta charset=\"utf-8\">\n"
        "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1, viewport-fit=cover\">\n"
        + frag[:head_end] + "\n</head>\n<body>\n" + frag[head_end:] + "\n</body>\n</html>\n")
pathlib.Path("web/index.html").write_text(full)
log.info("index.html %.0f KB", len(full.encode()) / 1024)
# GitHub Pages 发布目录 / publish copy for GitHub Pages (main branch /docs)
import shutil
pathlib.Path("docs/figs").mkdir(parents=True, exist_ok=True)
pathlib.Path("docs/index.html").write_text(full)
for f in pathlib.Path("web/figs").glob("*.jpg"):
    shutil.copy2(f, "docs/figs/" + f.name)
pathlib.Path("docs/.nojekyll").write_text("")
