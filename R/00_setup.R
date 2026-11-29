# ============================================================
# Scientific question / 科学问题:
#   公共设置：主题、配色、字体、底图与导出函数，保证全部图件风格一致。
#   Shared setup: theme, palette, fonts, basemap and export helpers.
# Main packages / 主要包: ggplot2, sf, patchwork, ragg
# Output directory / 输出路径: figures/png, figures/pdf, results/
# ============================================================
suppressPackageStartupMessages({
  library(ggplot2); library(dplyr); library(tidyr); library(readr)
  library(patchwork); library(scales); library(sf); library(ragg)
})
options(dplyr.summarise.inform = FALSE, warn = 1)
set.seed(20261129)  # 可复现 / reproducibility

FONT <- "PingFang SC"
# 经色盲校验的分类色 (validate_palette.js: ALL PASS) / CVD-validated categorical palette
PAL <- c(sv = "#2166AC", tech = "#009E73", hv = "#D55E00", vu = "#B2182B",
         extra = "#7B4FB8", gh = "#8C8C8C")
LAB <- c(sv = "中职（教育部口径）", tech = "技工学校（人社口径）", hv = "高职（专科）",
         vu = "职业本科", gh = "普通高中")
REG4_COL <- c("东部" = "#2166AC", "中部" = "#D55E00", "西部" = "#009E73", "东北" = "#7B4FB8")

theme_pub <- function(base = 8) {
  theme_classic(base_size = base, base_family = FONT) +
    theme(
      plot.title = element_text(face = "bold", size = base + 1, hjust = 0, margin = margin(b = 2)),
      plot.subtitle = element_text(size = base - 0.8, colour = "grey35", margin = margin(b = 4)),
      plot.tag = element_text(face = "bold", size = base + 3),
      axis.line = element_line(linewidth = 0.3, colour = "grey20"),
      axis.ticks = element_line(linewidth = 0.3, colour = "grey20"),
      axis.ticks.length = unit(1.2, "mm"),
      axis.text = element_text(colour = "grey15", size = base - 1),
      axis.title = element_text(size = base),
      legend.title = element_text(size = base - 0.5),
      legend.text = element_text(size = base - 1),
      legend.key.size = unit(3.2, "mm"),
      legend.background = element_blank(),
      panel.grid.major.y = element_line(linewidth = 0.2, colour = "grey90"),
      strip.background = element_blank(),
      strip.text = element_text(face = "bold", size = base),
      plot.caption = element_text(size = base - 2, colour = "grey40", hjust = 0)
    )
}
theme_map <- function(base = 8.5) {
  theme_void(base_size = base, base_family = FONT) +
    theme(plot.title = element_text(face = "bold", size = base + 1),
          plot.tag = element_text(face = "bold", size = base + 3),
          legend.position = c(0.10, 0.22), legend.title = element_text(size = base - 1),
          legend.text = element_text(size = base - 1.5), legend.key.height = unit(3, "mm"),
          legend.key.width = unit(2.5, "mm"))
}

# 图件来源注记 / standard source caption
SRC <- list(
  moe = "数据：教育部《全国教育事业发展统计公报》与教育统计数据；国家统计局统计公报与《中国统计年鉴》；全国教育经费执行情况统计公告。",
  prov = "数据：教育部教育统计数据（分地区表，教育部口径，不含技工学校）；国家统计局《中国统计年鉴》。底图审图号 GS(2024)0650。",
  out = "数据：教育部统计公报与教育统计数据；麦可思《中国高职生/本科生就业报告》；国家统计局农民工监测调查报告；《中国职业教育质量年度报告》。",
  henan = "数据：河南省教育厅《河南省教育事业发展统计公报》2017–2025；河南省统计局统计公报；教育部教育统计数据（分地区表）。")
with_src <- function(p, key) p + plot_annotation(caption = SRC[[key]],
  theme = theme(plot.caption = element_text(family = FONT, size = 6.5, colour = "grey40", hjust = 0)))
save_fig <- function(p, name, w = 180, h = 120) {
  # 同时导出 600 dpi PNG 与矢量 PDF（嵌入字体）/ export PNG (600 dpi) + vector PDF
  ragg::agg_png(file.path("figures/png", paste0(name, ".png")), width = w, height = h,
                units = "mm", res = 600, background = "white")
  print(p); invisible(dev.off())
  grDevices::cairo_pdf(file.path("figures/pdf", paste0(name, ".pdf")), width = w / 25.4,
                       height = h / 25.4, family = FONT)
  print(p); invisible(dev.off())
  message("saved: ", name)
}

# ---- 审图号底图 GS(2024)0650 / official basemap ----
MAP_DIR <- "/Users/dingchenchen/Documents/SDMs/GS(2024)0650审图号_CBNR中国shp"
CRS_CN <- "+proj=aea +lat_1=25 +lat_2=47 +lat_0=0 +lon_0=105 +x_0=0 +y_0=0 +ellps=WGS84 +units=m"
load_basemap <- function() {
  sf_use_s2(FALSE)
  prov <- st_read(file.path(MAP_DIR, "省.shp"), quiet = TRUE) |>
    st_make_valid() |> st_transform(CRS_CN) |>
    mutate(region = sub("(省|市|壮族自治区|回族自治区|维吾尔自治区|自治区|特别行政区)$", "", 省名))
  prov <- st_simplify(prov, dTolerance = 2000, preserveTopology = TRUE)
  line10 <- st_read(file.path(MAP_DIR, "十段线.shp"), quiet = TRUE) |> st_transform(CRS_CN)
  list(prov = prov, line10 = line10)
}
BM <- NULL
china_map <- function(df, var, title, fill_scale, legend_title = NULL) {
  # df: region + var；含南海诸岛小图 / province choropleth with South China Sea inset
  if (is.null(BM)) BM <<- load_basemap()
  m <- BM$prov |> left_join(df, by = "region")
  main <- ggplot(m) +
    geom_sf(aes(fill = .data[[var]]), colour = "white", linewidth = 0.12) +
    coord_sf(xlim = c(-2.7e6, 2.95e6), ylim = c(1.80e6, 6.0e6), expand = FALSE, datum = NA) +
    fill_scale + labs(title = title, fill = legend_title) + theme_map()
  inset <- ggplot(m) + geom_sf(aes(fill = .data[[var]]), colour = "white", linewidth = 0.08) +
    geom_sf(data = BM$line10, colour = "grey35", linewidth = 0.25) +
    coord_sf(xlim = c(0.33e6, 1.87e6), ylim = c(0.30e6, 2.35e6), expand = FALSE, datum = NA) +
    fill_scale + theme_void() + theme(legend.position = "none",
      panel.border = element_rect(fill = NA, colour = "grey40", linewidth = 0.25))
  main + inset_element(inset, left = 0.855, bottom = 0.0, right = 1.0, top = 0.27, align_to = "panel")
}
