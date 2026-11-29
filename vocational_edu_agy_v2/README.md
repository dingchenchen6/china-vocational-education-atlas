# 中国职业教育跨学科时空评估与河南省深度专题（v2.0 升级版）

本目录为严格版本隔离的 **v2.0 深化升级工程**（完全独立于 `vocational_edu_agy_v1/` 及工作区根目录中其他项目文件），新增教育教学难点审计、升学立交桥、15 年私营行业与细分专业薪资回报、熵权产教耦合协调度（CCD）以及河南省“五重锁定陷阱”深度专题。

## 目录结构

- `data_raw/`：国家统计局《中国统计年鉴-2025/2022》原表存档与 `data_provenance_v2.md` 溯源记录
- `data_clean/`：13 份经 45 项零误差审计的标准化 CSV 数据表
- `scripts/`：全流程可复现 R 代码（含中英双语注释）
  1. `01_build_v2_datasets.R`：原始数据整合与 6 项新增全国大数零误差审计
  2. `02_advanced_models_v2.R`：GAM、人口队列递推、熵权 CCD、Moran's *I*/LISA、扩展泰尔分解、PCA+Ward.D2、生态方差分解、面板混合模型、6 组正交截面回归（1,000x Bootstrap + 31 省 LOSO）、15 年行业薪酬 CAGR 与河南 14 维对标
  3. `03_figures_v2_all.R`：8 幅主图 + 2 幅扩展图三件套导出（450 dpi `.png` + 矢量 `.pdf` + 可编辑 `.pptx`）
  4. `04_export_web_data_v2.R`：导出纯前端离线数据束 `web/data_bundle_v2.json` & `data_bundle_v2.js`
- `results/`：全部统计结果 CSV、工作空间 RDS、`v2_data_audit_report.txt` 及 Outhwaite 风格 `tab_model_v2_*.html`
- `figures/`：10 组（30 个文件）顶刊出版级图表三件套（不含 SVG/TIFF）
- `manuscript/`：完整学术主报告（`.md` / `.docx`）与补充材料（`.md` / `.docx`）
- `web/`：叙事+交互双核离线可视化网页（直接双击 `web/index.html` 即可全功能浏览）

## 一键复现命令

```bash
export PATH="/opt/homebrew/bin:/usr/local/bin:$HOME/.local/bin:$PATH"
Rscript scripts/01_build_v2_datasets.R
Rscript scripts/02_advanced_models_v2.R
Rscript scripts/03_figures_v2_all.R
Rscript scripts/04_export_web_data_v2.R
```
