#!/usr/bin/env bash
# 一键复现（不含网络下载与 OCR 人工核读步骤）/ Reproduce analyses from saved raw files
set -euo pipefail
cd "$(dirname "$0")"
python3 scripts/05_build_panel.py
python3 scripts/06_parse_majors.py
python3 scripts/11_apprenticeship.py
Rscript R/01_national.R
Rscript R/02_spatial.R
Rscript R/03_drivers.R
Rscript R/04_projection.R
Rscript R/05_structure.R
Rscript R/06_typology.R
Rscript R/08_quality_outcomes.R
Rscript R/09_henan.R
Rscript R/10_robustness.R
Rscript R/13_journal_figures_jyyj.R
Rscript R/07_export_geo_svg.R
python3 scripts/09_export_web_data.py
python3 scripts/10_build_web.py
python3 scripts/08_build_docx.py
