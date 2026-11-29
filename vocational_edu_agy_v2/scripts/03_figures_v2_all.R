# ==============================================================================
# 03_figures_v2_all.R — v2 顶刊级精雕主图(Figs 1–8)与扩展图(ED Figs 1–2)三件套生成
# Publication-Grade Polished Main Figures (1–8) & Extended Data Figures (1–2)
# ==============================================================================
# Scientific question / 科学问题:
#   如何以Nature Portfolio视觉标准系统呈现全国26年演进、31省空间与产教耦合(CCD)格局、
#   教育教学师资难点、升学/就业/分专业与15年行业薪资回报, 以及河南省“五重锁定陷阱”?
# Objective / 分析目标:
#   生成 8 幅高信息密度精雕主图与 2 幅扩展诊断图, 严格导出三件套:
#   .png (450 dpi) + .pdf (vector) + .pptx (editable vector via officer + rvg)。
# Input data / 输入数据: data_clean/*.csv, results/models_workspace_v2.rds, china_std_map.R
# Expected output / 预期输出: figures/Fig1..Fig8.{png,pdf,pptx} & ED_Fig1..ED_Fig2.{png,pdf,pptx}
# Main packages / 主要包: ggplot2, patchwork, sf, ggrepel, ggspatial, officer, rvg, ragg, lme4, scales
# Output directory / 输出路径: /Users/dingchenchen/职业教育/vocational_edu_agy_v2/figures
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(patchwork)
  library(sf)
  library(ggrepel)
  library(ggspatial)
  library(scales)
  library(officer)
  library(rvg)
  library(ragg)
  library(lme4)
})

ROOT      <- "/Users/dingchenchen/职业教育/vocational_edu_agy_v2"
DIR_CLEAN <- file.path(ROOT, "data_clean")
DIR_RES   <- file.path(ROOT, "results")
DIR_FIG   <- file.path(ROOT, "figures")
dir.create(DIR_FIG, showWarnings = FALSE, recursive = TRUE)

ws        <- readRDS(file.path(DIR_RES, "models_workspace_v2.rds"))
funding   <- read_csv(file.path(DIR_CLEAN, "funding_per_student_2016_2023.csv"), show_col_types = FALSE)
labor     <- read_csv(file.path(DIR_CLEAN, "labor_mycos_2019_2025.csv"), show_col_types = FALSE)
pub_priv  <- read_csv(file.path(DIR_CLEAN, "public_private_structure_2024.csv"), show_col_types = FALSE)
prog_ts   <- read_csv(file.path(DIR_CLEAN, "progression_channels_2019_2025.csv"), show_col_types = FALSE)
majors    <- read_csv(file.path(DIR_CLEAN, "mycos_majors_earnings_2024.csv"), show_col_types = FALSE)

source(path.expand("~/Documents/china-camera-trap-synthesis/R/china_std_map.R"))
L_map <- cn_load()

# Nature Portfolio 精雕低饱和科学色板 / Refined Nature Palette
PAL <- list(
  ink = "#1F242B", slate = "#5F6B76", grid = "#E6EBF0",
  steel = "#34567E", mist = "#6C91B5", ice = "#C4D7E9",
  sage = "#3E7D7E", sage_lt = "#8BBAB8",
  terra = "#BC524A", terra_lt = "#E5A39D",
  ochre = "#C89342", plum = "#6F5878",
  henan = "#B5382E"
)

PAL_ARCH <- c(
  "I. Eastern High-R&D Coupled"      = "#34567E",
  "II. Populous Industrial-Carrying" = "#3E7D7E",
  "III. Shrinking Low-Load"          = "#C89342",
  "IV. High-Track Teacher-Strained"  = "#BC524A"
)
PAL_REG <- c("East" = "#34567E", "Central" = "#3E7D7E", "West" = "#C89342", "Northeast" = "#BC524A")

theme_nat <- function(base_size = 8.4) {
  theme_classic(base_size = base_size, base_family = "Helvetica") +
    theme(
      text               = element_text(colour = PAL$ink),
      axis.line          = element_line(colour = PAL$ink, linewidth = 0.42),
      axis.ticks         = element_line(colour = PAL$ink, linewidth = 0.38),
      axis.ticks.length  = unit(2.5, "pt"),
      axis.text          = element_text(colour = "#333A42", size = base_size - 0.7),
      axis.title         = element_text(colour = PAL$ink, size = base_size - 0.1, margin = margin(t = 4, r = 4)),
      panel.grid.major.y = element_line(colour = PAL$grid, linewidth = 0.28, linetype = "dashed"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      legend.background  = element_blank(),
      legend.key         = element_blank(),
      legend.title       = element_text(size = base_size - 0.6, face = "bold"),
      legend.text        = element_text(size = base_size - 0.9),
      plot.title         = element_text(size = base_size + 0.8, face = "bold", hjust = 0, margin = margin(b = 2.5)),
      plot.subtitle      = element_text(size = base_size - 1.0, colour = PAL$slate, hjust = 0, margin = margin(b = 6)),
      plot.tag           = element_text(size = base_size + 2.5, face = "bold", colour = PAL$ink),
      plot.margin        = margin(6, 10, 6, 6),
      strip.background   = element_blank(),
      strip.text         = element_text(face = "bold", size = base_size - 0.3)
    )
}

save_trio <- function(plot_obj, name, width_in = 11.4, height_in = 7.8, dpi = 450) {
  f_png  <- file.path(DIR_FIG, paste0(name, ".png"))
  f_pdf  <- file.path(DIR_FIG, paste0(name, ".pdf"))
  f_pptx <- file.path(DIR_FIG, paste0(name, ".pptx"))

  ragg::agg_png(f_png, width = width_in, height = height_in, units = "in", res = dpi, scaling = 1)
  print(plot_obj)
  dev.off()

  grDevices::cairo_pdf(f_pdf, width = width_in, height = height_in, family = "Helvetica")
  print(plot_obj)
  dev.off()

  ppt <- read_pptx()
  sw <- 13.33; sh <- 7.5
  scale_f <- min((sw - 0.5) / width_in, (sh - 0.5) / height_in)
  w_put <- width_in * scale_f; h_put <- height_in * scale_f
  ppt <- add_slide(ppt, layout = "Blank", master = "Office Theme")
  ppt <- ph_with(
    ppt, value = dml(ggobj = plot_obj, bg = "white"),
    location = ph_location(left = (sw - w_put) / 2, top = (sh - h_put) / 2, width = w_put, height = h_put)
  )
  print(ppt, target = f_pptx)
  cat(sprintf("[SAVED TRIO] %s (.png %.0fdpi, .pdf, .pptx)\n", name, dpi))
}

wrap_titled_map <- function(map_obj, title_s, sub_s) {
  hdr <- ggplot() + theme_void() +
    labs(title = title_s, subtitle = sub_s) +
    theme(
      plot.title = element_text(size = 8.8, face = "bold", colour = PAL$ink, margin = margin(b = 1)),
      plot.subtitle = element_text(size = 7.1, colour = PAL$slate, margin = margin(b = 1)),
      plot.margin = margin(2, 4, 0, 4)
    )
  wrap_elements(full = (hdr / wrap_elements(full = map_obj)) + plot_layout(heights = c(0.085, 1)))
}

arch_df <- ws$arch_df
nat_ts  <- ws$nat_ts
nat_gam <- ws$nat_gam_pred
coh_fc  <- ws$cohort_fc

# ==============================================================================
# FIGURE 1: 26-Year Temporal Regimes, Dual Scope, 2036 Cliff & Funding Inversion
# ==============================================================================
p1a <- ggplot(nat_gam, aes(x = year)) +
  annotate("rect", xmin = 2000, xmax = 2010, ymin = 20, ymax = 56, fill = "#EEF3F8", alpha = 0.65) +
  annotate("rect", xmin = 2010, xmax = 2018, ymin = 20, ymax = 56, fill = "#F8F4EE", alpha = 0.65) +
  annotate("rect", xmin = 2018, xmax = 2021, ymin = 20, ymax = 56, fill = "#EDF5F4", alpha = 0.7) +
  annotate("rect", xmin = 2021, xmax = 2025.6, ymin = 20, ymax = 56, fill = "#FAF0EE", alpha = 0.65) +
  annotate("text", x = 2005, y = 54.5, label = "I. Expansion", size = 2.4, colour = PAL$steel, fontface = "bold") +
  annotate("text", x = 2014, y = 54.5, label = "II. Contraction", size = 2.4, colour = "#8A652A", fontface = "bold") +
  annotate("text", x = 2019.5, y = 54.5, label = "III. Pulse", size = 2.3, colour = PAL$sage, fontface = "bold") +
  annotate("text", x = 2023.3, y = 54.5, label = "IV. Divergence", size = 2.3, colour = PAL$terra, fontface = "bold") +
  geom_vline(xintercept = 2021, linetype = "dotted", colour = PAL$terra, linewidth = 0.5) +
  geom_ribbon(aes(ymin = sve_gam_fit - 1.96 * sve_gam_se, ymax = sve_gam_fit + 1.96 * sve_gam_se), fill = PAL$steel, alpha = 0.16) +
  geom_line(aes(y = sve_gam_fit, colour = "Full Scope (incl. Technical Schools)"), linewidth = 0.95) +
  geom_point(aes(y = sve_share_hs_total_adm, colour = "Full Scope (incl. Technical Schools)"), size = 1.55) +
  geom_line(aes(y = sve_share_hs_moe_adm, colour = "MOE-Only Scope (excl. Technical)"), linewidth = 0.78, linetype = "dashed") +
  geom_point(aes(y = sve_share_hs_moe_adm, colour = "MOE-Only Scope (excl. Technical)"), size = 1.4, shape = 21, fill = "white", stroke = 0.6) +
  annotate("segment", x = 2025, xend = 2025, y = 26.2, yend = 32.3, colour = PAL$terra, linewidth = 0.55, arrow = arrow(ends = "both", length = unit(1.3, "mm"))) +
  annotate("text", x = 2021.3, y = 22.8, label = "2025 gap: 7.3 pp\n(1.57M technical)", size = 2.3, colour = PAL$terra, hjust = 0, lineheight = 0.95) +
  annotate("text", x = 2010, y = 52.3, label = "2010 peak: 51.0%", size = 2.35, colour = PAL$steel, fontface = "bold") +
  scale_colour_manual(values = c("Full Scope (incl. Technical Schools)" = PAL$steel, "MOE-Only Scope (excl. Technical)" = PAL$terra), name = NULL) +
  scale_x_continuous(breaks = seq(2000, 2025, 5), expand = expansion(mult = c(0.02, 0.04))) +
  scale_y_continuous(limits = c(20, 56), breaks = seq(20, 55, 5)) +
  labs(tag = "a", title = "Secondary vocational share & accounting split (2000–2025)",
       subtitle = "GAM full-scope R² = 0.983; 2021 MOE removal of technical schools creates an artificial cliff",
       x = NULL, y = "SVE share of senior HS admissions (%)") +
  theme_nat() + theme(legend.position = c(0.32, 0.14), legend.key.width = unit(14, "pt"))

p1b <- ggplot(nat_ts, aes(x = year)) +
  geom_vline(xintercept = 2019, linetype = "dotted", colour = PAL$sage, linewidth = 0.5) +
  geom_line(aes(y = hve_voc_share_he_adm, colour = "Higher Voc. share of HE admissions (%)"), linewidth = 0.95) +
  geom_point(aes(y = hve_voc_share_he_adm, colour = "Higher Voc. share of HE admissions (%)"), size = 1.55) +
  geom_line(aes(y = tech_share_in_sve_adm, colour = "Technical schools share of full SVE (%)"), linewidth = 0.9) +
  geom_point(aes(y = tech_share_in_sve_adm, colour = "Technical schools share of full SVE (%)"), size = 1.45, shape = 17) +
  annotate("text", x = 2018.6, y = 60.0, label = "2019 +1M HVE\nexpansion pulse", size = 2.3, colour = PAL$sage, hjust = 1, lineheight = 0.95) +
  annotate("text", x = 2025.2, y = 58.8, label = "2025: 53.0%\n(87 voc. univ.)", size = 2.3, colour = PAL$steel, hjust = 1, lineheight = 0.95, fontface = "bold") +
  annotate("text", x = 2025.2, y = 34.0, label = "2025: 29.7%\n(resilient)", size = 2.3, colour = PAL$ochre, hjust = 1, lineheight = 0.95, fontface = "bold") +
  scale_colour_manual(values = c("Higher Voc. share of HE admissions (%)" = PAL$steel, "Technical schools share of full SVE (%)" = PAL$ochre), name = NULL) +
  scale_x_continuous(breaks = seq(2000, 2025, 5), expand = expansion(mult = c(0.02, 0.04))) +
  scale_y_continuous(limits = c(10, 64), breaks = seq(10, 60, 10)) +
  labs(tag = "b", title = "Upward shift to higher VET & technical school resilience",
       subtitle = "HVE holds >52% of HE intake; technical schools rise from 20.2% (2015) to 29.7% (2025)",
       x = NULL, y = "Structural share (%)") +
  theme_nat() + theme(legend.position = c(0.45, 0.50), legend.key.width = unit(14, "pt"))

coh_plot <- coh_fc %>%
  mutate(hs_m = hs_total_adm/100, hve_m = hve_proj_base/100, hve_lo = hve_proj_low/100, hve_hi = hve_proj_high/100,
         sve_m = sve_proj_base/100, sve_lo = sve_proj_low/100, sve_hi = sve_proj_high/100)

p1c <- ggplot(coh_plot, aes(x = year)) +
  annotate("rect", xmin = 2025.5, xmax = 2036.4, ymin = 0, ymax = 21.8, fill = "#F4F7FA", alpha = 0.85) +
  geom_vline(xintercept = 2025.5, linetype = "dashed", colour = PAL$slate, linewidth = 0.45) +
  geom_ribbon(data = filter(coh_plot, year >= 2026), aes(ymin = hve_lo, ymax = hve_hi), fill = PAL$sage, alpha = 0.20) +
  geom_ribbon(data = filter(coh_plot, year >= 2026), aes(ymin = sve_lo, ymax = sve_hi), fill = PAL$terra, alpha = 0.16) +
  geom_line(aes(y = hs_m, colour = "Total senior HS cohort"), linewidth = 0.95) +
  geom_point(data = filter(coh_plot, year <= 2025), aes(y = hs_m, colour = "Total senior HS cohort"), size = 1.4) +
  geom_line(aes(y = hve_m, colour = "Higher VET demand (3-yr lag)"), linewidth = 0.9) +
  geom_point(data = filter(coh_plot, year <= 2025), aes(y = hve_m, colour = "Higher VET demand (3-yr lag)"), size = 1.4) +
  geom_line(aes(y = sve_m, colour = "Full SVE demand (32.9% base)"), linewidth = 0.85, linetype = "longdash") +
  annotate("point", x = 2027, y = 17.93, colour = PAL$ink, size = 2.3) +
  annotate("text", x = 2027.3, y = 19.6, label = "2027 HS Peak: 17.93M", size = 2.35, fontface = "bold", colour = PAL$ink, hjust = 0) +
  annotate("text", x = 2036.2, y = 14.3, label = "2036: 9.08M\n(-49.3%)", size = 2.3, colour = PAL$ink, hjust = 1, lineheight = 0.95, fontface = "bold") +
  annotate("point", x = 2030, y = 6.87, colour = PAL$sage, size = 2.2) +
  annotate("text", x = 2030.2, y = 8.4, label = "2030 HVE Peak: 6.87M", size = 2.3, colour = PAL$sage, fontface = "bold", hjust = 0) +
  annotate("text", x = 2026.0, y = 1.1, label = "Cohort forecast ->", size = 2.25, colour = PAL$slate, hjust = 0, fontface = "italic") +
  scale_colour_manual(values = c("Total senior HS cohort" = PAL$ink, "Higher VET demand (3-yr lag)" = PAL$sage, "Full SVE demand (32.9% base)" = PAL$terra), name = NULL) +
  scale_x_continuous(breaks = seq(2015, 2036, 3), expand = expansion(mult = c(0.02, 0.03))) +
  scale_y_continuous(limits = c(0, 21.8), breaks = seq(0, 20, 4)) +
  labs(tag = "c", title = "Demographic cohort wave: 2027/2030 peaks & 2036 cliff",
       subtitle = "Propagated from CSY-2025 observed cohorts (pre->pri 0.987, pri->jr 0.978, jr->HS 0.970)",
       x = "Year", y = "Annual intake (millions)") +
  theme_nat() + theme(legend.position = "bottom", legend.key.width = unit(12, "pt"))

fund_long <- funding %>%
  select(year, `Higher Education (All)` = he_per_student, `General High School` = gen_hs_per_student, `Secondary Vocational` = sve_per_student) %>%
  pivot_longer(-year, names_to = "type", values_to = "yuan") %>%
  mutate(type = factor(type, levels = c("Higher Education (All)", "General High School", "Secondary Vocational")))

p1d <- ggplot() +
  geom_vline(xintercept = 2017.5, linetype = "dotted", colour = PAL$slate, linewidth = 0.45) +
  geom_ribbon(data = filter(funding, year >= 2018), aes(x = year, ymin = sve_per_student/1000, ymax = gen_hs_per_student/1000), fill = PAL$terra, alpha = 0.22) +
  geom_line(data = fund_long, aes(x = year, y = yuan/1000, colour = type), linewidth = 0.92) +
  geom_point(data = fund_long, aes(x = year, y = yuan/1000, colour = type), size = 1.8) +
  annotate("text", x = 2017.35, y = 24.8, label = "Operating\nonly", size = 2.15, colour = PAL$slate, hjust = 1, lineheight = 0.92) +
  annotate("text", x = 2017.7, y = 24.8, label = "Full public budget scope", size = 2.2, colour = PAL$slate, hjust = 0) +
  annotate("text", x = 2020.9, y = 14.3, label = "Inverted gap widens 11x:\n-141 RMB (2018) -> -1,592 RMB (2023)\n(SVE < Gen. HS & < Junior HS 18.26k)",
           size = 2.25, colour = PAL$terra, hjust = 0.5, lineheight = 0.95) +
  scale_colour_manual(values = c("Higher Education (All)" = PAL$steel, "General High School" = PAL$sage, "Secondary Vocational" = PAL$terra), name = NULL) +
  scale_x_continuous(breaks = 2016:2023) +
  scale_y_continuous(limits = c(11, 25.8), breaks = seq(12, 24, 3)) +
  labs(tag = "d", title = "The Cost-Funding Paradox: per-student fiscal inversion",
       subtitle = "Official MOE/MOF/NBS bulletins (2016–2023); lab-intensive SVE receives less than Gen. HS",
       x = "Year", y = "Public budget per student (1,000 RMB)") +
  theme_nat() + theme(legend.position = "bottom", legend.key.width = unit(12, "pt"))

fig1 <- (p1a | p1b) / (p1c | p1d) + plot_layout(heights = c(1, 1.08))
save_trio(fig1, "Fig1_Temporal_Regimes_Cohort_Forecast", width_in = 11.6, height_in = 8.2)

# ==============================================================================
# FIGURE 2: China Standard Map GS(2024)0650 — 4-Dim Spatial Atlas (with CCD!)
# ==============================================================================
map_sf <- L_map$prov %>%
  left_join(arch_df %>% select(prov, sve_share_adm, hve_share_adm, str_sve_2024, ccd_D), by = c("NAME" = "prov"))

m2a <- wrap_titled_map(
  cn_map(list(geom_sf(data = map_sf, aes(fill = sve_share_adm), colour = NA)),
         list(scale_fill_gradientn(colours = c("#F2F5F9","#B9CFE3","#6C91B5","#34567E","#1B3250"),
                                   na.value = "#E6E6E2", limits = c(16, 42), breaks = c(20, 28, 36),
                                   name = "SVE share\n(%)", guide = guide_colorbar(barwidth = unit(3.2,"mm"), barheight = unit(15,"mm")))),
         tag = NULL, north = TRUE, legend = "bl"),
  "a  Secondary vocational share of HS intake (2024)",
  "Range: 16.8% (Gansu) to 41.3% (Qinghai); Henan = 25.9%; 4-KNN Moran's I = 0.187 (P = 0.027)"
)

m2b <- wrap_titled_map(
  cn_map(list(geom_sf(data = map_sf, aes(fill = hve_share_adm), colour = NA)),
         list(scale_fill_gradientn(colours = c("#F2F7F6","#B7D6D4","#6CA7A6","#3E7D7E","#1C4B4C"),
                                   na.value = "#E6E6E2", limits = c(15, 66), breaks = c(20, 40, 60),
                                   name = "HVE share\n(%)", guide = guide_colorbar(barwidth = unit(3.2,"mm"), barheight = unit(15,"mm")))),
         tag = NULL, north = TRUE, legend = "bl"),
  "b  Higher vocational share of HE intake (2024)",
  "Range: 15.7% (Beijing) to 64.5% (Guangxi); Henan = 62.6% (#3); Queen I = 0.218 (P = 0.023)"
)

m2c <- wrap_titled_map(
  cn_map(list(geom_sf(data = map_sf, aes(fill = str_sve_2024), colour = NA)),
         list(scale_fill_gradientn(colours = c("#34567E","#B9CFE3","#F6F3EC","#E2A679","#BC524A","#7A221D"),
                                   values = rescale(c(8, 13, 18, 22, 32, 43)),
                                   na.value = "#E6E6E2", limits = c(8, 43), breaks = c(10, 20, 30, 40),
                                   name = "SVE S:T\nratio", guide = guide_colorbar(barwidth = unit(3.2,"mm"), barheight = unit(15,"mm")))),
         tag = NULL, north = TRUE, legend = "bl"),
  "c  SVE student-teacher ratio & overload zones (2024)",
  "5.05x disparity (8.4 Jilin vs 42.6 Guizhou); 8 prov. breach 20:1 ceiling; Henan = 18.5"
)

m2d <- wrap_titled_map(
  cn_map(list(geom_sf(data = map_sf, aes(fill = ccd_D), colour = NA)),
         list(scale_fill_gradientn(colours = c("#BC524A","#E4B382","#F2F4F0","#77B2AE","#285A7A"),
                                   na.value = "#E6E6E2", limits = c(0.44, 0.83), breaks = c(0.50, 0.60, 0.70, 0.80),
                                   name = "CCD (D)", guide = guide_colorbar(barwidth = unit(3.2,"mm"), barheight = unit(15,"mm")))),
         tag = NULL, north = TRUE, legend = "bl"),
  "d  Industry-VET Coupling Coordination Degree (CCD, 2024)",
  "Strongest clustering: Queen Moran's I = 0.409 (P = 0.0002); East >= 0.70 vs Henan = 0.527 (#26)"
)

fig2 <- (m2a | m2b) / (m2c | m2d) +
  plot_annotation(
    caption = "Note: Basemap follows MNR China Standard Map GS(2024)0650 (Albers equal-area projection). Quantitative analyses cover 31 mainland provinces; gray areas lie outside the 31-province NBS scope.",
    theme = theme(plot.caption = element_text(size = 7.0, colour = PAL$slate, hjust = 0))
  )
save_trio(fig2, "Fig2_China_Spatial_Patterns_CCD_GS20240650", width_in = 11.4, height_in = 8.9)

# ==============================================================================
# FIGURE 3: Provincial SVE Shifts, Extended Theil Decomposition & S:T Ratio Gap
# ==============================================================================
db_df <- arch_df %>%
  mutate(
    dir_grp = case_when(prov == "河南" ~ "Henan (Focus)", delta_sve_share_pp >= 0 ~ "Increase / Stable", TRUE ~ "Contraction"),
    prov_ord = reorder(prov_en, sve_share_adm)
  )

p3a <- ggplot(db_df, aes(y = prov_ord)) +
  geom_vline(xintercept = 28.8, linetype = "dotted", colour = PAL$slate, linewidth = 0.45) +
  geom_segment(aes(x = sve_share_adm_2021, xend = sve_share_adm, yend = prov_ord, colour = dir_grp),
               linewidth = 0.68, arrow = arrow(length = unit(1.3, "mm"), type = "closed")) +
  geom_point(aes(x = sve_share_adm_2021), colour = PAL$slate, size = 1.4, alpha = 0.75) +
  geom_point(aes(x = sve_share_adm, colour = dir_grp), size = 1.9) +
  annotate("text", x = 29.2, y = 2.3, label = "2024 Nat. avg\n28.8%", size = 2.3, colour = PAL$slate, hjust = 0, lineheight = 0.95) +
  scale_colour_manual(values = c("Contraction" = PAL$terra, "Increase / Stable" = PAL$sage, "Henan (Focus)" = "#202020"), name = "2021 -> 2024 shift") +
  scale_x_continuous(limits = c(14, 46.5), breaks = seq(15, 45, 5)) +
  labs(tag = "a", title = "Provincial SVE track shifts (2021 -> 2024)",
       subtitle = "Gray: 2021; arrows: 2024 (MOE scope). Henan fell -8.3 pp (34.2% -> 25.9%)",
       x = "SVE share of senior HS admissions (%)", y = NULL) +
  theme_nat(base_size = 8.0) +
  theme(axis.text.y = element_text(size = 6.9), panel.grid.major.y = element_line(colour = "#F0F2F5", linewidth = 0.25),
        legend.position = c(0.75, 0.16))

th_df <- ws$theil_all %>%
  filter(year == 2024, metric %in% c("sve_share_adm","hve_share_adm","sve_str_calc","he_senior_pct","wage_priv_mfg_mo","ccd_D")) %>%
  mutate(
    metric_lbl = recode(metric,
      "sve_str_calc" = "SVE S:T Ratio", "he_senior_pct" = "HE Full-Prof %",
      "wage_priv_mfg_mo" = "Private Mfg Wage", "ccd_D" = "Industry-VET CCD",
      "hve_share_adm" = "HVE Share", "sve_share_adm" = "SVE Share"
    ),
    metric_lbl = factor(metric_lbl, levels = c("Industry-VET CCD", "Private Mfg Wage", "SVE Share", "HVE Share", "HE Full-Prof %", "SVE S:T Ratio"))
  ) %>%
  select(metric_lbl, between_share_pct, within_share_pct, theil_total) %>%
  pivot_longer(c(between_share_pct, within_share_pct), names_to = "comp", values_to = "pct") %>%
  mutate(comp = if_else(comp == "within_share_pct", "Within macro-regions (provincial divergence)", "Between East/Central/West/Northeast"))

p3b <- ggplot(th_df, aes(x = pct, y = metric_lbl, fill = comp)) +
  geom_col(width = 0.60, alpha = 0.92) +
  geom_text(data = filter(th_df, comp == "Within macro-regions (provincial divergence)"),
            aes(x = pct / 2, label = sprintf("%.1f%%", pct)), colour = "white", size = 2.45, fontface = "bold") +
  geom_text(data = distinct(th_df, metric_lbl, theil_total),
            aes(x = 102, y = metric_lbl, label = sprintf("T=%.3f", theil_total)),
            inherit.aes = FALSE, hjust = 0, size = 2.35, colour = PAL$ink) +
  scale_fill_manual(values = c("Within macro-regions (provincial divergence)" = PAL$steel, "Between East/Central/West/Northeast" = PAL$ochre), name = NULL) +
  scale_x_continuous(limits = c(0, 122), breaks = seq(0, 100, 25), expand = expansion(mult = c(0, 0))) +
  labs(tag = "b", title = "Extended Theil inequality decomposition (2024)",
       subtitle = "Education metrics: 81%–84% within-region; CCD & wages show stronger East–West gaps",
       x = "Share of total Theil inequality (%)", y = NULL) +
  theme_nat(base_size = 8.0) +
  theme(legend.position = "bottom", legend.direction = "vertical",
        panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = PAL$grid, linetype = "dashed"))

st_df <- arch_df %>%
  mutate(lbl_flag = str_sve_2024 >= 20 | str_sve_2024 <= 11.5 | prov %in% c("北京","上海","江苏","浙江","山东","河南","四川"))

p3c <- ggplot(st_df, aes(x = str_gen_hs_2024, y = str_sve_2024, colour = archetype_en)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = PAL$slate, linewidth = 0.5) +
  geom_hline(yintercept = 20, linetype = "dotted", colour = PAL$terra, linewidth = 0.6) +
  geom_point(aes(size = sve_enr / 1e5), alpha = 0.85) +
  geom_point(data = filter(st_df, prov == "河南"), aes(size = sve_enr / 1e5), shape = 21, fill = NA, colour = PAL$ink, stroke = 1.2, show.legend = FALSE) +
  geom_text_repel(data = filter(st_df, lbl_flag), aes(label = prov_en, fontface = if_else(prov == "河南", "bold", "plain")),
                  size = 2.35, max.overlaps = 24, force = 4.0, box.padding = 0.35, point.padding = 0.25, seed = 42, segment.size = 0.3, bg.color = "white", bg.r = 0.14, show.legend = FALSE) +
  annotate("text", x = 9.3, y = 21.6, label = "MOE statutory ceiling (20:1)", size = 2.35, colour = PAL$terra, hjust = 0, fontface = "bold") +
  annotate("text", x = 15.0, y = 10.6, label = "1:1 parity line\n(SVE = Gen. HS)", size = 2.15, colour = PAL$slate, hjust = 1, lineheight = 0.95) +
  scale_colour_manual(values = PAL_ARCH, guide = "none") +
  scale_size_continuous(range = c(1.6, 5.2), breaks = c(2.5, 5.0, 7.5), name = "SVE enrolment (100k)") +
  scale_x_continuous(limits = c(9, 15.2)) + scale_y_continuous(limits = c(7, 45)) +
  labs(tag = "c", title = "SVE vs general HS student-teacher ratio (2024)",
       subtitle = "25/31 provinces have worse SVE S:T than Gen. HS; Henan (18.5) nears 20:1 ceiling",
       x = "General high school student-teacher ratio", y = "SVE student-teacher ratio") +
  theme_nat(base_size = 8.0) + theme(legend.position = c(0.24, 0.80))

fig3 <- p3a | (p3b / p3c + plot_layout(heights = c(0.95, 1.2))) + plot_layout(widths = c(1.05, 1.15))
save_trio(fig3, "Fig3_Regional_Inequality_Theil_STR", width_in = 11.4, height_in = 7.8)

# ==============================================================================
# FIGURE 4: PCA Ordination, Variance Partitioning & 4-Model Driver Forest Plot
# ==============================================================================
load_df <- read_csv(file.path(DIR_RES, "pca_loadings_v2.csv"), show_col_types = FALSE) %>%
  mutate(label_en = recode(variable,
    "sve_share_adm" = "SVE share", "hve_share_adm" = "HVE share", "voc_bach_share" = "Voc. Bach.",
    "str_sve_2024" = "SVE S:T", "delta_sve_share_pp" = "SVE shift", "log_gdp_pc" = "Log GDP/cap",
    "ind_rd_intensity_pct" = "Ind. R&D", "fiscal_self_suff_pct" = "Fiscal cap."
  ), PC1_sc = PC1 * 3.7, PC2_sc = PC2 * 3.7)
hulls <- arch_df %>% group_by(archetype_en) %>% slice(chull(PC1, PC2)) %>% ungroup()

p4a <- ggplot(arch_df, aes(x = PC1, y = PC2, colour = archetype_en, fill = archetype_en)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = PAL$grid, linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = PAL$grid, linewidth = 0.45) +
  geom_polygon(data = hulls, alpha = 0.13, linewidth = 0.45) +
  geom_segment(data = load_df, aes(x = 0, y = 0, xend = PC1_sc, yend = PC2_sc), inherit.aes = FALSE, colour = "#5B636B", linewidth = 0.4, arrow = arrow(length = unit(1.3, "mm"), type = "closed")) +
  geom_text_repel(data = load_df, aes(x = PC1_sc * 1.15, y = PC2_sc * 1.15, label = label_en), inherit.aes = FALSE, size = 2.2, colour = PAL$ink, fontface = "italic", bg.color = "white", bg.r = 0.14, force = 3.2, box.padding = 0.28, seed = 11) +
  geom_point(size = 2.3, alpha = 0.9) +
  geom_point(data = filter(arch_df, prov == "河南"), size = 3.2, shape = 21, fill = NA, colour = PAL$ink, stroke = 1.1, show.legend = FALSE) +
  geom_text_repel(aes(label = prov_en, fontface = if_else(prov == "河南", "bold", "plain")), size = 2.05, max.overlaps = 18, force = 2.4, box.padding = 0.25, seed = 25, bg.color = "white", bg.r = 0.12, segment.size = 0.25, show.legend = FALSE) +
  scale_colour_manual(values = PAL_ARCH, name = NULL) + scale_fill_manual(values = PAL_ARCH, name = NULL) +
  labs(tag = "a", title = "PCA ordination of 31 provincial VET systems",
       subtitle = sprintf("PC1 (%.1f%%: fiscal-R&D) vs PC2 (%.1f%%: SVE intensity & strain); Henan circled", ws$pca_var_exp[1], ws$pca_var_exp[2]),
       x = sprintf("PC1 (%.1f%% variance)", ws$pca_var_exp[1]), y = sprintf("PC2 (%.1f%% variance)", ws$pca_var_exp[2])) +
  theme_nat(base_size = 8.0) + theme(legend.position = "bottom", legend.text = element_text(size = 6.7)) +
  guides(colour = guide_legend(nrow = 2), fill = guide_legend(nrow = 2))

vp_plot_df <- tibble(
  component = c("Demographic & Urban-Rural (Marginal, P=0.013*)", "Fiscal & Governance (Marginal, P=0.070)",
                "Industry & Tech (Marginal, P=0.156)", "Shared: All Three Pillars [g]",
                "Unique: Demographic & Urban-Rural [b]", "Unique: Fiscal & Governance [c]", "Shared: Demographic + Fiscal [e]"),
  group = c(rep("Marginal Total", 3), rep("Partitioned Fractions", 4)),
  adj_r2_pct = c(13.55, 9.39, 4.44, 7.41, 3.96, 2.01, 1.41)
) %>% mutate(component = factor(component, levels = rev(component)))

p4b <- ggplot(vp_plot_df, aes(x = adj_r2_pct, y = component, colour = group)) +
  geom_segment(aes(x = 0, xend = adj_r2_pct, yend = component), linewidth = 1.1, alpha = 0.85) +
  geom_point(size = 3.1) +
  geom_text(aes(label = sprintf("%.1f%%", adj_r2_pct)), hjust = -0.35, size = 2.45, colour = PAL$ink) +
  scale_colour_manual(values = c("Marginal Total" = PAL$steel, "Partitioned Fractions" = PAL$sage), name = NULL) +
  scale_x_continuous(limits = c(0, 17.5), breaks = seq(0, 15, 5)) +
  labs(tag = "b", title = "Ecological variance partitioning (vegan::varpart)",
       subtitle = "5-dim VET matrix; demographic pillar is sole significant driver (9,999 perms)",
       x = "Adjusted R² explained (%)", y = NULL) +
  theme_nat(base_size = 8.0) + theme(legend.position = c(0.72, 0.22), panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = PAL$grid, linetype = "dashed"))

coef_df <- ws$cs_coef_boot %>%
  filter(model %in% c("HVE_Share_2024", "SVE_Suppression", "HE_AdvTitle_2024", "Tuition_Share_23"), term != "(Intercept)") %>%
  mutate(
    model_lbl = factor(recode(model,
      "HVE_Share_2024"   = "HVE Share (%)\nAdj. R² = 0.626",
      "SVE_Suppression"  = "SVE Suppression (%)\nMax VIF = 4.48",
      "HE_AdvTitle_2024" = "HE Adv. Title (%)\nAdj. R² = 0.578",
      "Tuition_Share_23" = "Tuition Share (%)\nAdj. R² = 0.664"
    ), levels = c("HVE Share (%)\nAdj. R² = 0.626", "SVE Suppression (%)\nMax VIF = 4.48",
                  "HE Adv. Title (%)\nAdj. R² = 0.578", "Tuition Share (%)\nAdj. R² = 0.664")),
    term_lbl = recode(term,
      "z_nonurb" = "Non-urban junior HS %", "z_fisc" = "Fiscal self-sufficiency",
      "z_edushr" = "Fiscal edu. budget %", "z_pop" = "Log resident pop.",
      "z_sec" = "Sec. industry GDP %", "z_rd" = "Industrial R&D/GDP"
    ),
    sig_flag = if_else(p.value < 0.05, "P < 0.05", if_else(p.value < 0.10, "P < 0.10", "NS"))
  )

p4c <- ggplot(coef_df, aes(x = estimate, y = reorder(term_lbl, estimate), colour = sig_flag)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = PAL$slate, linewidth = 0.45) +
  geom_errorbar(aes(xmin = boot_ci_low, xmax = boot_ci_high), width = 0, linewidth = 0.45, alpha = 0.55, orientation = "y") +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.22, linewidth = 0.9, orientation = "y") +
  geom_point(size = 2.1) +
  facet_wrap(~ model_lbl, scales = "free_x", ncol = 4) +
  scale_colour_manual(values = c("P < 0.05" = PAL$terra, "P < 0.10" = PAL$ochre, "NS" = PAL$mist), name = NULL) +
  labs(tag = "c", title = "Standardized driver effects across 4 institutional outcomes (OLS + 1,000x Bootstrap 95% CIs)",
       subtitle = "Thick bars: OLS 95% CI; thin extensions: Bootstrap CI; all residual Moran's I P > 0.40",
       x = "Standardized effect (percentage points per +1 SD)", y = NULL) +
  theme_nat(base_size = 7.9) + theme(legend.position = "bottom", panel.grid.major.y = element_line(colour = "#F0F2F5", linewidth = 0.25), panel.grid.major.x = element_line(colour = PAL$grid, linetype = "dashed"))

fig4 <- ((p4a | p4b) + plot_layout(widths = c(1.22, 0.98))) / p4c + plot_layout(heights = c(1.15, 0.95))
save_trio(fig4, "Fig4_Multivariate_Drivers_VarPart_Forest", width_in = 11.6, height_in = 8.5)

# ==============================================================================
# FIGURE 5 (NEW): Teaching Quality & Industry-VET Coupling Bottlenecks (4 Panels)
# ==============================================================================
# Panel 5a: 31-Province HE Full-Professor & Associate-Professor Share (Lollipop / Dumbbell)
prof_df <- arch_df %>%
  mutate(
    prov_ord = reorder(prov_en, he_adv_title_pct),
    is_hn = prov == "河南"
  )

p5a <- ggplot(prof_df, aes(y = prov_ord)) +
  geom_vline(xintercept = 12.13, linetype = "dotted", colour = PAL$steel, linewidth = 0.45) +
  geom_vline(xintercept = 40.34, linetype = "dotted", colour = PAL$sage, linewidth = 0.45) +
  geom_segment(aes(x = he_senior_pct, xend = he_adv_title_pct, yend = prov_ord, colour = is_hn), linewidth = 0.7) +
  geom_point(aes(x = he_senior_pct, colour = is_hn), size = 1.8, shape = 16) +
  geom_point(aes(x = he_adv_title_pct, colour = is_hn), size = 1.9, shape = 17) +
  annotate("text", x = 12.6, y = 32.15, label = "Nat. Full Prof: 12.1%", size = 2.15, colour = PAL$steel, hjust = 0, fontface = "bold") +
  annotate("text", x = 40.9, y = 32.15, label = "Nat. Senior+Assoc: 40.3%", size = 2.15, colour = PAL$sage, hjust = 0, fontface = "bold") +
  annotate("segment", x = 31.2, xend = 42.5, y = 3.0, yend = 4.6, colour = PAL$henan, linewidth = 0.45, linetype = "solid") +
  annotate("text", x = 43.2, y = 4.8, label = "Henan: 6.6% Full (#31/31)\n30.3% Adv. (#29/31)", size = 2.2, colour = PAL$henan, fontface = "bold", hjust = 0, lineheight = 0.95) +
  scale_colour_manual(values = c("FALSE" = PAL$mist, "TRUE" = PAL$henan), guide = "none") +
  scale_x_continuous(limits = c(4, 72), breaks = seq(10, 70, 15)) +
  scale_y_discrete(expand = expansion(add = c(0.6, 2.2))) +
  labs(tag = "a", title = "HE faculty title structure across 31 provinces (2024)",
       subtitle = "Dots: Full professor %; triangles: Full + Associate % (CSY-2025 Table 21-15)",
       x = "Share of HE full-time faculty (%)", y = NULL) +
  theme_nat(base_size = 7.9) + theme(axis.text.y = element_text(size = 6.6), panel.grid.major.y = element_line(colour = "#F2F4F7", linewidth = 0.22))

# Panel 5b: Rural Dilution of Senior Teaching Quality (Non-urban Junior HS vs HE Adv Title %)
p5b <- ggplot(arch_df, aes(x = jr_nonurban_pct, y = he_adv_title_pct)) +
  geom_smooth(method = "lm", colour = PAL$steel, fill = PAL$ice, alpha = 0.35, linewidth = 0.9) +
  geom_point(aes(colour = archetype_en, size = he_ft_teachers / 1e4), alpha = 0.88) +
  geom_point(data = filter(arch_df, prov == "河南"), aes(size = he_ft_teachers / 1e4), shape = 21, fill = NA, colour = PAL$henan, stroke = 1.3, show.legend = FALSE) +
  geom_text_repel(
    data = filter(arch_df, prov %in% c("北京","上海","辽宁","吉林","黑龙江","江苏","广东","山东","河南","江西","广西","海南","西藏","贵州")),
    aes(label = prov_en, fontface = if_else(prov == "河南", "bold", "plain")),
    size = 2.2, max.overlaps = 18, seed = 17, bg.color = "white", bg.r = 0.13, show.legend = FALSE
  ) +
  annotate("text", x = 10, y = 26.5, label = "Controlled beta = -3.94 pp/SD\n(P = 0.018, Boot CI [-7.08, -0.61])\nQueen Moran's I = 0.190 (P = 0.030)",
           size = 2.25, colour = PAL$steel, hjust = 0, fontface = "bold", lineheight = 0.95) +
  scale_colour_manual(values = PAL_ARCH, guide = "none") +
  scale_size_continuous(range = c(1.6, 5.2), breaks = c(4, 10, 15), name = "HE faculty (10k)") +
  scale_y_continuous(limits = c(22, 70)) +
  labs(tag = "b", title = "Urban-rural faculty dilution in higher education (2024)",
       subtitle = "Provinces absorbing larger rural cohorts suffer significantly lower senior-title density",
       x = "Non-urban (township & rural) junior HS share (%)", y = "HE senior + associate professor share (%)") +
  theme_nat(base_size = 8.0) + theme(legend.position = c(0.84, 0.82))

# Panel 5c: Teaching Workload & Private Faculty Exposure across Educational Tiers (2024–2025)
tier_teach <- tibble(
  tier = factor(c("General HS\n(2024)", "Voc. Bachelor\n(2025)", "Secondary Voc.\n(2024)", "Higher Voc.\n(2025)"),
                levels = c("General HS\n(2024)", "Voc. Bachelor\n(2025)", "Secondary Voc.\n(2024)", "Higher Voc.\n(2025)")),
  str_val = c(12.70, 16.24, 16.85, 18.46),
  priv_teacher_pct = c(19.45, 43.59, 19.85, 24.21) # CSY-2025 Table 21-5 exact: 447632/2301798, 19724/45254, 144799/729391, 173606/717036
)

p5c <- ggplot(tier_teach, aes(x = str_val, y = priv_teacher_pct)) +
  geom_vline(xintercept = 18.0, linetype = "dotted", colour = PAL$terra, linewidth = 0.5) +
  geom_point(aes(colour = tier), size = 5.5, alpha = 0.92) +
  geom_text_repel(aes(label = sprintf("%s\nS:T = %.2f | Priv = %.1f%%", gsub("\n", " ", tier), str_val, priv_teacher_pct), colour = tier),
                  size = 2.3, fontface = "bold", box.padding = 0.55, seed = 8, show.legend = FALSE, lineheight = 0.95) +
  annotate("text", x = 18.1, y = 45.5, label = "HVE exceeds 18:1\nstatutory ratio", size = 2.2, colour = PAL$terra, hjust = 0, lineheight = 0.95) +
  annotate("text", x = 12.6, y = 45.5, label = "Dual-qualified SVE faculty:\n56.7% (2023) -> 57.5% (2025)\nGraduate degree (2023): 9.4%",
           size = 2.15, colour = PAL$slate, hjust = 0, vjust = 1, lineheight = 0.95) +
  scale_colour_manual(values = c(PAL$sage, PAL$plum, PAL$ochre, PAL$terra), guide = "none") +
  scale_x_continuous(limits = c(12, 20.8), breaks = seq(12, 20, 2)) +
  scale_y_continuous(limits = c(14, 49), breaks = seq(15, 45, 10)) +
  labs(tag = "c", title = "Teaching strain & private-faculty reliance by tier",
       subtitle = "HVE carries the heaviest S:T load (18.46:1); Voc. Bachelor relies heavily on private staff (43.6%)",
       x = "National student-teacher ratio", y = "Private institution share of full-time teachers (%)") +
  theme_nat(base_size = 8.0)

# Panel 5d: Industry-VET Coupling Coordination Diagnostic (U1 vs U2, 45-deg Synchronization Line)
p5d <- ggplot(arch_df, aes(x = U2_ind_sys, y = U1_vet_sys)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = PAL$slate, linewidth = 0.5) +
  geom_abline(slope = 1, intercept = 0.08, linetype = "dotted", colour = "#CBD3DC", linewidth = 0.4) +
  geom_abline(slope = 1, intercept = -0.08, linetype = "dotted", colour = "#CBD3DC", linewidth = 0.4) +
  geom_point(aes(fill = ccd_D, size = (hve_enr + sve_enr) / 1e6), shape = 21, colour = PAL$ink, stroke = 0.45, alpha = 0.92) +
  geom_point(data = filter(arch_df, prov == "河南"), aes(size = (hve_enr + sve_enr) / 1e6), shape = 21, fill = NA, colour = PAL$henan, stroke = 1.4, show.legend = FALSE) +
  geom_text_repel(
    data = filter(arch_df, prov %in% c("上海","北京","浙江","江苏","广东","山东","河南","四川","贵州","吉林","黑龙江","云南","西藏","天津","重庆","陕西")),
    aes(label = sprintf("%s (%.2f)", prov_en, ccd_D), fontface = if_else(prov == "河南", "bold", "plain")),
    size = 2.15, max.overlaps = 22, force = 2.4, box.padding = 0.3, seed = 14, bg.color = "white", bg.r = 0.13
  ) +
  annotate("text", x = 0.17, y = 0.61, label = "VET-ahead / Industry-lagging", size = 2.25, colour = PAL$terra, hjust = 0, fontface = "bold") +
  annotate("text", x = 0.77, y = 0.21, label = "Industry-ahead / VET quality lagging", size = 2.25, colour = PAL$steel, hjust = 1, fontface = "bold") +
  scale_fill_gradientn(colours = c("#BC524A","#E4B382","#F2F4F0","#77B2AE","#285A7A"), limits = c(0.44, 0.83), name = "CCD (D)") +
  scale_size_continuous(range = c(2.0, 6.2), breaks = c(0.5, 1.5, 2.5), name = "VET students (M)") +
  scale_x_continuous(limits = c(0.14, 0.80)) + scale_y_continuous(limits = c(0.18, 0.65)) +
  labs(tag = "d", title = "Industry-VET coupling & synchronization (CCD, 2024)",
       subtitle = "Entropy-weighted U1 (VET quality) vs U2 (industry & wage pull); Henan locked in dual-low zone",
       x = "Regional industry & wage pull index (U2)", y = "VET supply & quality index (U1)") +
  theme_nat(base_size = 8.0) + theme(legend.position = "bottom", legend.key.width = unit(16, "pt"))

fig5 <- (p5a | p5b) / (p5c | p5d) + plot_layout(widths = c(1.0, 1.08), heights = c(1.12, 1.0))
save_trio(fig5, "Fig5_Teaching_Quality_CCD_Bottlenecks", width_in = 11.8, height_in = 8.6)

# ==============================================================================
# FIGURE 6 (NEW): Progression, Major Wage Premium, 15-Yr Industry Wages & Wage Pull
# ==============================================================================
# Panel 6a: Vertical Progression Channels (5-Year Transfer + Upgrade-to-Bachelor Rate)
p6a_df <- prog_ts %>% filter(year >= 2019)
p6a <- ggplot(p6a_df, aes(x = year)) +
  geom_col(data = filter(p6a_df, !is.na(five_yr_transfer_10k)), aes(y = five_yr_transfer_10k / 2.8), fill = PAL$ice, width = 0.50, alpha = 0.88) +
  geom_text(data = filter(p6a_df, !is.na(five_yr_transfer_10k)), aes(y = (five_yr_transfer_10k / 2.8) * 0.45, label = sprintf("%.0fk", five_yr_transfer_10k * 10)), size = 2.15, colour = PAL$steel, fontface = "bold") +
  geom_line(data = filter(p6a_df, !is.na(hve_zsb_rate_pct)), aes(y = hve_zsb_rate_pct, colour = "HVE upgrade-to-bachelor rate (%, MyCOS)"), linewidth = 1.0) +
  geom_point(data = filter(p6a_df, !is.na(hve_zsb_rate_pct)), aes(y = hve_zsb_rate_pct, colour = "HVE upgrade-to-bachelor rate (%, MyCOS)"), size = 2.3) +
  geom_text(data = filter(p6a_df, year %in% c(2019, 2021, 2024)), aes(y = hve_zsb_rate_pct + 1.5, label = sprintf("%.1f%%", hve_zsb_rate_pct)), size = 2.25, colour = PAL$terra, fontface = "bold") +
  annotate("text", x = 2018.8, y = 26.0, label = "Bars: 5-yr HVE transfer intake (MOE)\nSVE progression to tertiary: ~60%–65%\nVoc. Bach. ZSB: 44.1k (24) -> 46.6k (25)",
           size = 2.1, colour = PAL$slate, hjust = 0, vjust = 1, lineheight = 0.95) +
  scale_colour_manual(values = c("HVE upgrade-to-bachelor rate (%, MyCOS)" = PAL$terra), name = NULL) +
  scale_x_continuous(breaks = 2019:2025) +
  scale_y_continuous(limits = c(0, 27.0), breaks = seq(0, 25, 5),
                     sec.axis = sec_axis(~ . * 2.8, name = "5-yr integrated transfer intake (10k)", breaks = seq(0, 70, 14))) +
  labs(tag = "a", title = "Vertical progression channels: transfers & upgrades",
       subtitle = "SVE->HVE transfers hit 587k–607k/yr while HVE->Bachelor rate tripled to 20.7%",
       x = "Year / Cohort", y = "HVE upgrade-to-bachelor rate (%)") +
  theme_nat(base_size = 8.0) + theme(legend.position = "bottom")

# Panel 6b: Skill Premium vs Credential Premium across MyCOS Majors & Benchmarks
maj_df <- majors %>% mutate(major_ord = reorder(major_en, monthly_wage_rmb))
p6b <- ggplot(maj_df, aes(x = monthly_wage_rmb, y = major_ord, colour = category)) +
  geom_vline(xintercept = 4683, linetype = "dotted", colour = PAL$slate, linewidth = 0.45) +
  geom_vline(xintercept = 6435, linetype = "dashed", colour = PAL$terra, linewidth = 0.45) +
  geom_segment(aes(x = 4000, xend = monthly_wage_rmb, yend = major_ord), linewidth = 1.2, alpha = 0.85) +
  geom_point(size = 3.2) +
  geom_text(aes(label = ifelse(!is.na(satisfaction_pct),
                               sprintf("%s RMB (Sat %d%%)", format(monthly_wage_rmb, big.mark=","), satisfaction_pct),
                               sprintf("%s RMB", format(monthly_wage_rmb, big.mark=",")))),
            hjust = -0.09, size = 2.15, colour = PAL$ink) +
  scale_colour_manual(values = c("Rail & Transit (Green)" = PAL$steel, "Rail & Transit" = PAL$mist,
                                 "NEV / Mfg (Green)" = PAL$sage, "HVE Benchmark" = PAL$ochre, "UG Benchmark" = PAL$terra), name = NULL) +
  scale_x_continuous(limits = c(4000, 8250), breaks = seq(4000, 7500, 1000)) +
  labs(tag = "b", title = "Skill premium vs credential premium (MyCOS)",
       subtitle = "Top rail/NEV HVE majors (5.1k–5.8k, 82% relevance) close 70%+ of the UG gap",
       x = "Starting monthly wage 6 months post-graduation (RMB)", y = NULL) +
  theme_nat(base_size = 7.9) + theme(legend.position = "bottom", legend.text = element_text(size = 6.5),
                                     panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = PAL$grid, linetype = "dashed")) +
  guides(colour = guide_legend(nrow = 2))

# Panel 6c: 15-Year Private Sector Industry Wage Evolution (CSY-2025 Table 4-13, 2010–2024)
iw_long <- ws$ind_wages %>%
  select(year, `IT & Software` = it_software, `Health & Care` = health_care, `Manufacturing` = manufacturing,
         `All Private Avg` = all_private, `Transport & Log.` = transport_log, `Construction` = construction, `Education` = education) %>%
  pivot_longer(-year, names_to = "ind", values_to = "wage")
iw_end <- iw_long %>% filter(year == 2024) %>%
  left_join(tibble(ind = c("IT & Software","Health & Care","Manufacturing","All Private Avg","Transport & Log.","Construction","Education"),
                   cagr = c("10.3%","9.3%","9.5%","9.0%","8.4%","7.8%","7.6%")), by = "ind")

p6c <- ggplot(iw_long, aes(x = year, y = wage / 1000, colour = ind, linetype = ind == "All Private Avg")) +
  geom_line(linewidth = 0.9) +
  geom_point(data = filter(iw_long, year %in% c(2010, 2019, 2024)), size = 1.6) +
  geom_text_repel(data = iw_end, aes(label = sprintf("%s (%.1fk, %s)", ind, wage/1000, cagr)),
                  xlim = c(2024.3, 2030.5), hjust = 0, size = 2.15, direction = "y", segment.size = 0.25, show.legend = FALSE) +
  scale_colour_manual(values = c("IT & Software" = PAL$plum, "Health & Care" = PAL$sage, "Manufacturing" = PAL$terra,
                                 "All Private Avg" = PAL$ink, "Transport & Log." = PAL$steel, "Construction" = PAL$ochre, "Education" = PAL$mist), guide = "none") +
  scale_linetype_manual(values = c("FALSE" = "solid", "TRUE" = "dashed"), guide = "none") +
  scale_x_continuous(limits = c(2010, 2030.5), breaks = c(2010, 2014, 2018, 2022, 2024)) +
  scale_y_continuous(limits = c(15, 136), breaks = seq(20, 120, 20)) +
  labs(tag = "c", title = "15-year private-sector wage returns by VET industry",
       subtitle = "CSY-2025 Table 4-13 (73%+ HVE enter private firms); Mfg (9.5% CAGR) overtook Construction & Edu.",
       x = "Year", y = "Annual private-sector wage (1,000 RMB)") +
  theme_nat(base_size = 8.0)

# Panel 6d: Regional Wage Gravity Mismatch (Private Mfg Monthly Wage vs HVE Share)
p6d <- ggplot(arch_df, aes(x = wage_priv_mfg_mo, y = hve_share_adm, colour = archetype_en)) +
  annotate("rect", xmin = 4100, xmax = mean(arch_df$wage_priv_mfg_mo), ymin = 50, ymax = 67.5, fill = "#BC524A", alpha = 0.06) +
  geom_vline(xintercept = mean(arch_df$wage_priv_mfg_mo), linetype = "dashed", colour = PAL$slate, linewidth = 0.45) +
  geom_hline(yintercept = 50, linetype = "dashed", colour = PAL$slate, linewidth = 0.45) +
  geom_point(aes(size = hve_enr / 1e5), alpha = 0.88) +
  geom_point(data = filter(arch_df, prov == "河南"), aes(size = hve_enr / 1e5), shape = 21, fill = NA, colour = PAL$henan, stroke = 1.4, show.legend = FALSE) +
  geom_text_repel(
    data = filter(arch_df, prov %in% c("北京","上海","江苏","广东","浙江","山东","河南","四川","广西","贵州","云南","黑龙江","吉林","天津","福建")),
    aes(label = prov_en, fontface = if_else(prov == "河南", "bold", "plain")),
    size = 2.15, max.overlaps = 22, force = 2.6, box.padding = 0.30, seed = 19, bg.color = "white", bg.r = 0.13, show.legend = FALSE
  ) +
  annotate("text", x = 4150, y = 74.8, label = "Talent outflow trap (shaded): high HVE output + low local mfg wage\nHenan: 4,355 RMB/mo (#30/31) vs 62.6% HVE share (#3/31)",
           size = 2.15, colour = PAL$henan, hjust = 0, vjust = 1, fontface = "bold", lineheight = 0.96) +
  scale_colour_manual(values = PAL_ARCH, name = NULL) +
  scale_size_continuous(range = c(1.6, 5.4), breaks = c(3, 9, 15), name = "HVE students (100k)") +
  scale_x_continuous(limits = c(4100, 10600), breaks = seq(4500, 10500, 1500)) +
  scale_y_continuous(limits = c(13, 76), breaks = seq(20, 70, 10)) +
  labs(tag = "d", title = "Regional wage gravity & HVE talent outflow mismatch",
       subtitle = "Private mfg monthly wage (Table 4-13) vs HVE carrying load; East pulls inland VET talent",
       x = "Private-sector manufacturing monthly wage (RMB, 2024)", y = "Higher vocational share of HE intake (%)") +
  theme_nat(base_size = 8.0) + theme(legend.position = "bottom", legend.box = "vertical", legend.spacing.y = unit(1, "pt"), legend.text = element_text(size = 6.5)) +
  guides(colour = guide_legend(nrow = 2), size = guide_legend(nrow = 1))

fig6 <- (p6a | p6b) / (p6c | p6d) + plot_layout(heights = c(1.0, 1.12))
save_trio(fig6, "Fig6_Progression_Employment_Wages", width_in = 11.8, height_in = 8.8)

# ==============================================================================
# FIGURE 7 (NEW — HENAN DEEP-DIVE): The "Five-Fold Lock-In Trap" of Henan Province
# ==============================================================================
hn_ts  <- ws$henan_ts
hn_zsb <- ws$henan_zsb
hn_fnd <- ws$henan_fnd
hn_prf <- ws$hn_profile

# Panel 7a: Henan 2021–2025 General HS Breaking 1M vs SVE Steep Contraction (-29.6%)
p7a <- ggplot(hn_ts, aes(x = year)) +
  geom_line(aes(y = gen_hs_adm_10k * 10, colour = "General HS admissions"), linewidth = 1.0) +
  geom_point(aes(y = gen_hs_adm_10k * 10, colour = "General HS admissions"), size = 2.2) +
  geom_line(aes(y = sve_moe_adm_10k * 10, colour = "MOE SVE admissions"), linewidth = 1.0) +
  geom_point(aes(y = sve_moe_adm_10k * 10, colour = "MOE SVE admissions"), size = 2.2) +
  geom_point(data = filter(hn_ts, !is.na(sve_full_adm_10k)), aes(y = sve_full_adm_10k * 10, colour = "Full SVE incl. Technical"), size = 3.2, shape = 17) +
  geom_text(data = filter(hn_ts, year == 2021), aes(y = gen_hs_adm_10k * 10 + 48, label = "851k"), size = 2.25, colour = PAL$steel, fontface = "bold") +
  geom_text(data = filter(hn_ts, year == 2025), aes(y = gen_hs_adm_10k * 10 + 48, label = "1.01M"), size = 2.25, colour = PAL$steel, fontface = "bold") +
  geom_text(data = filter(hn_ts, year == 2021), aes(y = sve_moe_adm_10k * 10 - 52, label = "442k"), size = 2.25, colour = PAL$terra, fontface = "bold") +
  geom_text(data = filter(hn_ts, year == 2025), aes(y = sve_moe_adm_10k * 10 - 52, label = "312k"), size = 2.25, colour = PAL$terra, fontface = "bold") +
  annotate("text", x = 2023.85, y = 538, label = "2024 Full SVE: 467k\n(incl. 124k technical)", size = 2.15, colour = PAL$ochre, fontface = "bold", lineheight = 0.95) +
  annotate("text", x = 2022.9, y = 735, label = "Gen. HS crossed 1.01M (+18.6%)\nMOE SVE fell -29.6% (34.2% -> 23.6%)\n2025: 116 HVE (#1) vs 3 Voc. Univ.",
           size = 2.15, colour = PAL$ink, hjust = 0.5, lineheight = 0.96) +
  scale_colour_manual(values = c("General HS admissions" = PAL$steel, "MOE SVE admissions" = PAL$terra, "Full SVE incl. Technical" = PAL$ochre), name = NULL) +
  scale_x_continuous(breaks = 2021:2025) + scale_y_continuous(limits = c(200, 1140), breaks = seq(200, 1000, 200)) +
  labs(tag = "a", title = "Henan senior HS divergence (2021–2025)",
       subtitle = "Official Henan Bulletins; steep MOE SVE contraction alongside Gen. HS surge",
       x = "Year", y = "Annual admissions (thousands)") +
  theme_nat(base_size = 8.0) + theme(legend.position = "bottom", legend.text = element_text(size = 6.9))

# Panel 7b: Henan Double Squeeze — Public Budget Funding Gap (2023) & ZSB Public Shrinkage (2023–2025)
zsb_long <- hn_zsb %>%
  select(year, `Public Quota` = public_plan_10k, `Private Quota` = private_plan_10k) %>%
  pivot_longer(-year, names_to = "sector", values_to = "val_10k") %>%
  mutate(val_k = val_10k * 10, sector = factor(sector, levels = c("Private Quota", "Public Quota")))

p7b <- ggplot(zsb_long, aes(x = factor(year), y = val_k, fill = sector)) +
  geom_col(width = 0.52, alpha = 0.92) +
  geom_text(aes(label = sprintf("%.1fk", val_k)), position = position_stack(vjust = 0.5), colour = "white", size = 2.5, fontface = "bold") +
  geom_text(data = hn_zsb, aes(x = factor(year), y = (public_plan_10k + private_plan_10k) * 10 + 5.8,
                               label = sprintf("Pub rate: %.1f%%\nPriv share: %.1f%%", public_rate_pct, private_share_pct)),
            inherit.aes = FALSE, size = 2.2, colour = PAL$ink, lineheight = 0.93) +
  annotate("text", x = 2.0, y = 117, label = "2023 Per-Student Public Budget Gap:\nHenan SVE 9,891 RMB = 55.4% of Nat. (17,869)\nHenan SVE / Gen. HS = 81.6% (Nat. 91.8%)",
           size = 2.15, colour = PAL$henan, fontface = "bold", lineheight = 0.95) +
  scale_fill_manual(values = c("Private Quota" = PAL$terra, "Public Quota" = PAL$steel), name = NULL) +
  scale_y_continuous(limits = c(0, 128), breaks = seq(0, 100, 20)) +
  labs(tag = "b", title = "Henan ZSB public squeeze & fiscal funding chasm",
       subtitle = "250k applicants in 2025 compete for 20.5k public seats (8.2% rate; 74.9% private quota)",
       x = "Henan ZSB admission year", y = "Admission quota (thousands)") +
  theme_nat(base_size = 8.0) + theme(legend.position = "bottom")

# Panel 7c: Henan 14-Dimension Z-Score Diverging Fingerprint vs 31 Provinces (Exact National Ranks!)
hn_prf_plot <- hn_prf %>%
  mutate(
    grp = if_else(z_score >= 0, "Above National Mean (Scale / Burden)", "Below National Mean (Quality / Return)"),
    lbl_rank = sprintf("%s  [#%d/31]", label_en, rank_desc_of_31),
    lbl_ord = reorder(lbl_rank, z_score)
  )

p7c <- ggplot(hn_prf_plot, aes(x = z_score, y = lbl_ord, colour = grp)) +
  geom_vline(xintercept = 0, colour = PAL$ink, linewidth = 0.45) +
  geom_segment(aes(x = 0, xend = z_score, yend = lbl_ord), linewidth = 1.25, alpha = 0.88) +
  geom_point(size = 2.7) +
  geom_text(aes(label = sprintf("%+.2f", z_score), hjust = if_else(z_score >= 0, -0.25, 1.25)), size = 2.15, colour = PAL$ink, fontface = "bold") +
  scale_colour_manual(values = c("Above National Mean (Scale / Burden)" = PAL$steel, "Below National Mean (Quality / Return)" = PAL$henan), name = NULL) +
  scale_x_continuous(limits = c(-1.85, 3.05), breaks = seq(-1.5, 2.5, 1)) +
  labs(tag = "c", title = "Henan 14-dimension standardized profile vs 31 provinces",
       subtitle = "Extreme inversion: #1–#3 in student volume & tuition burden vs #25–#31 in faculty, wages & cohort shift",
       x = "Standardized Z-score relative to 31-province mean", y = NULL) +
  theme_nat(base_size = 7.8) + theme(legend.position = "bottom", axis.text.y = element_text(size = 6.9),
                                     panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = PAL$grid, linetype = "dashed"))

# Panel 7d: 2021–2024 Primary School Enrolment Change (31 Provinces Early Warning — Henan -9.5% / -959k!)
pri_df <- arch_df %>%
  mutate(
    bar_grp = case_when(prov == "河南" ~ "Henan (-9.5%, -959k)", pri_chg_21_24_pct >= 0 ~ "Expanding cohort", TRUE ~ "Contracting cohort"),
    prov_ord = reorder(prov_en, pri_chg_21_24_pct)
  )

p7d <- ggplot(pri_df, aes(x = pri_chg_21_24_pct, y = prov_ord, fill = bar_grp)) +
  geom_vline(xintercept = 0, colour = PAL$ink, linewidth = 0.4) +
  geom_col(width = 0.68, alpha = 0.92) +
  annotate("text", x = -15.6, y = 13.5, label = "Henan 2021–2024 primary:\n10.12M -> 9.16M (-959k, -9.5%)\n2025 births plunged -19.8%\n(762k -> 611k) -> steeper\npost-2030 VET cliff than Nat.",
           size = 2.15, colour = PAL$henan, hjust = 0, fontface = "bold", lineheight = 0.95) +
  scale_fill_manual(values = c("Expanding cohort" = PAL$sage, "Contracting cohort" = PAL$ice, "Henan (-9.5%, -959k)" = PAL$henan), name = NULL) +
  scale_x_continuous(limits = c(-16.2, 14), breaks = seq(-15, 10, 5)) +
  labs(tag = "d", title = "Early demographic warning: primary cohort shift (2021–2024)",
       subtitle = "CSY-2022 & 2025 Table 21-19 (6–12 yr lead indicator for HS/HVE intake)",
       x = "Primary school enrolment change 2021 -> 2024 (%)", y = NULL) +
  theme_nat(base_size = 7.8) + theme(axis.text.y = element_text(size = 6.5), legend.position = "bottom",
                                     panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = PAL$grid, linetype = "dashed"))

fig7 <- (p7a | p7b) / (p7c | p7d) + plot_layout(heights = c(0.95, 1.25))
save_trio(fig7, "Fig7_Henan_DeepDive_FiveFold_Trap", width_in = 12.0, height_in = 9.0)

# ==============================================================================
# FIGURE 8: Four Archetypes Z-Score Fingerprint & 2035 Governance Matrix (Henan Highlighted)
# ==============================================================================
prof_z <- arch_df %>%
  mutate(across(c(sve_share_adm, hve_share_adm, voc_bach_share, str_sve_2024,
                  ccd_D, he_adv_title_pct, wage_priv_mfg_mo, fiscal_self_suff_pct), ~ as.numeric(scale(.)))) %>%
  group_by(archetype_en) %>%
  summarise(
    `SVE Track Share` = mean(sve_share_adm), `HVE Absorption` = mean(hve_share_adm),
    `Voc. Bachelor %` = mean(voc_bach_share), `SVE S:T Overload` = mean(str_sve_2024),
    `Industry-VET CCD`= mean(ccd_D), `HE Adv. Title %` = mean(he_adv_title_pct),
    `Private Mfg Wage`= mean(wage_priv_mfg_mo), `Fiscal Capacity` = mean(fiscal_self_suff_pct),
    .groups = "drop"
  ) %>%
  pivot_longer(-archetype_en, names_to = "dim", values_to = "z_val") %>%
  mutate(
    dim = factor(dim, levels = c("Industry-VET CCD", "Private Mfg Wage", "Fiscal Capacity", "HE Adv. Title %",
                                 "Voc. Bachelor %", "HVE Absorption", "SVE Track Share", "SVE S:T Overload")),
    archetype_short = recode(archetype_en,
      "I. Eastern High-R&D Coupled" = "Type I\nEastern\n(n = 8)", "II. Populous Industrial-Carrying" = "Type II\nPopulous\n(n = 16)",
      "III. Shrinking Low-Load" = "Type III\nShrinking\n(n = 4)", "IV. High-Track Teacher-Strained" = "Type IV\nStrained\n(n = 3)"
    )
  )

p8a <- ggplot(prof_z, aes(x = archetype_short, y = dim, fill = z_val)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  geom_text(aes(label = sprintf("%+.2f", z_val), colour = abs(z_val) > 0.95), size = 2.55, fontface = "bold", show.legend = FALSE) +
  scale_colour_manual(values = c("FALSE" = PAL$ink, "TRUE" = "white")) +
  scale_fill_gradient2(low = PAL$steel, mid = "#F7F7F5", high = PAL$terra, midpoint = 0, limits = c(-1.6, 2.7), name = "Mean\nZ-score") +
  labs(tag = "a", title = "Z-score fingerprint of 4 VET archetypes (v2)",
       subtitle = "Updated with CCD, faculty title & mfg wage dimensions", x = NULL, y = NULL) +
  theme_nat(base_size = 8.0) + theme(axis.line = element_blank(), axis.ticks = element_blank(), panel.grid.major.y = element_blank())

p8b <- ggplot(arch_df, aes(x = hve_share_adm, y = str_sve_2024, colour = archetype_en)) +
  annotate("rect", xmin = 50, xmax = 68, ymin = 20, ymax = 47, fill = "#BC524A", alpha = 0.08) +
  annotate("rect", xmin = 13, xmax = 50, ymin = 20, ymax = 47, fill = "#C89342", alpha = 0.07) +
  annotate("rect", xmin = 50, xmax = 68, ymin = 4,  ymax = 20, fill = "#3E7D7E", alpha = 0.07) +
  annotate("rect", xmin = 13, xmax = 50, ymin = 4,  ymax = 20, fill = "#34567E", alpha = 0.06) +
  geom_vline(xintercept = 50, linetype = "dashed", colour = PAL$slate, linewidth = 0.45) +
  geom_hline(yintercept = 20, linetype = "dashed", colour = PAL$terra, linewidth = 0.55) +
  geom_point(aes(size = (hve_enr + sve_enr) / 1e6), alpha = 0.88) +
  geom_point(data = filter(arch_df, prov == "河南"), aes(size = (hve_enr + sve_enr) / 1e6), shape = 21, fill = NA, colour = PAL$ink, stroke = 1.4, show.legend = FALSE) +
  geom_text_repel(
    data = filter(arch_df, prov %in% c("北京","上海","天津","吉林","黑龙江","甘肃","西藏","江苏","浙江","广东","山东","河南","四川","广西","贵州","青海","海南","安徽","江西","云南","福建")),
    aes(label = prov_en, fontface = if_else(prov == "河南", "bold", "plain")),
    size = 2.25, max.overlaps = 24, force = 3.0, box.padding = 0.30, seed = 7, bg.color = "white", bg.r = 0.13, segment.size = 0.28, show.legend = FALSE
  ) +
  annotate("text", x = 14.2, y = 45.8, label = "Q2: Targeted S:T Relief\n(Special teacher posts)", hjust = 0, vjust = 1, size = 2.3, colour = "#8C6B32", fontface = "bold", lineheight = 0.95) +
  annotate("text", x = 67.2, y = 45.8, label = "Q1: Emergency Fiscal Relief\n(1.3x funding + central posts)", hjust = 1, vjust = 1, size = 2.3, colour = PAL$terra, fontface = "bold", lineheight = 0.95) +
  annotate("text", x = 14.2, y = 4.6, label = "Q3: Tech-Frontiers & Reskilling\n(Industry hubs + consolidation)", hjust = 0, vjust = 0, size = 2.25, colour = PAL$steel, fontface = "bold", lineheight = 0.95) +
  annotate("text", x = 67.2, y = 4.6, label = "Q4: Scale-to-Quality Upgrade\n(Public voc. univ. + wage lift)", hjust = 1, vjust = 0, size = 2.25, colour = PAL$sage, fontface = "bold", lineheight = 0.95) +
  scale_colour_manual(values = PAL_ARCH, name = NULL) +
  scale_size_continuous(range = c(1.7, 5.6), breaks = c(0.5, 1.5, 2.5), name = "VET students (M)") +
  scale_x_continuous(limits = c(13, 68)) + scale_y_continuous(limits = c(4, 47)) +
  labs(tag = "b", title = "Differentiated 2035 governance diagnostic matrix",
       subtitle = "31 provinces by HVE carrying load vs SVE teacher strain (Henan circled at high-scale edge)",
       x = "Higher vocational share of HE intake (%)", y = "SVE student-teacher ratio") +
  theme_nat(base_size = 8.0) + theme(legend.position = "bottom", legend.box = "vertical", legend.spacing.y = unit(1, "pt"), legend.text = element_text(size = 6.9)) +
  guides(colour = guide_legend(nrow = 2), size = guide_legend(nrow = 1))

fig8 <- (p8a | p8b) + plot_layout(widths = c(0.84, 1.38))
save_trio(fig8, "Fig8_Archetypes_2035_Governance_Matrix", width_in = 12.2, height_in = 6.6)

# ==============================================================================
# EXTENDED DATA FIG 1: CCD LISA Spatial Clusters (GS20240650) & Extended LOSO Audit
# ==============================================================================
lisa_ccd <- ws$lisa_all %>% filter(variable == "ccd_D")
map_lisa <- L_map$prov %>% left_join(lisa_ccd, by = c("NAME" = "prov"))

ed1a <- wrap_titled_map(
  cn_map(list(geom_sf(data = map_lisa, aes(fill = lisa_cluster), colour = NA)),
         list(scale_fill_manual(values = c("High-High" = PAL$steel, "Low-Low" = PAL$terra,
                                           "High-Low" = PAL$ochre, "Low-High" = PAL$sage_lt, "Not Significant" = "#EAECEF"),
                                na.value = "#E6E6E2", na.translate = FALSE, name = "CCD LISA (P<0.10)")),
         tag = NULL, north = TRUE, legend = "bl"),
  "a  Local Moran's I (LISA) clusters for Industry-VET CCD (2024)",
  "High-High eastern coastal belt (YRD + Fujian) vs Low-Low southwestern periphery (Yunnan)"
)

loso_df <- ws$loso_tbl %>%
  filter(term != "(Intercept)", model %in% c("HVE_Share_2024", "HE_AdvTitle_2024", "Wage_PrivMfg_2024")) %>%
  mutate(
    model_lbl = recode(model, "HVE_Share_2024" = "HVE Share 2024 (%)",
                       "HE_AdvTitle_2024" = "HE Adv. Title Share (%)", "Wage_PrivMfg_2024" = "Private Mfg Wage (RMB/mo)"),
    term_lbl = recode(term, "z_nonurb" = "Non-urban junior HS", "z_edushr" = "Fiscal edu. share",
                      "z_pop" = "Log population", "z_sec" = "Sec. industry share", "z_rd" = "Ind. R&D intensity")
  )

ed1b <- ggplot(loso_df, aes(y = term_lbl, x = orig_est, colour = same_sign_rate == 100)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = PAL$slate, linewidth = 0.45) +
  geom_segment(aes(x = loso_min, xend = loso_max, yend = term_lbl), linewidth = 1.4, alpha = 0.82) +
  geom_point(size = 2.4) +
  facet_wrap(~ model_lbl, scales = "free", ncol = 1) +
  scale_colour_manual(values = c("TRUE" = PAL$steel, "FALSE" = PAL$ochre),
                      labels = c("TRUE" = "100% sign-stable (31/31)", "FALSE" = "90%–97% sign-stable"), name = NULL) +
  labs(tag = "b", title = "Leave-one-province-out (LOSO) sensitivity audit (v2)",
       subtitle = "Exact [min, max] range across 31 omitted-province fits for HVE, faculty & wage models",
       x = "Standardized coefficient range", y = NULL) +
  theme_nat(base_size = 8.0) + theme(legend.position = "bottom")

ed_fig1 <- (ed1a | ed1b) + plot_layout(widths = c(1.18, 0.94))
save_trio(ed_fig1, "ED_Fig1_CCD_LISA_and_LOSO_v2", width_in = 11.4, height_in = 6.9)

# ==============================================================================
# EXTENDED DATA FIG 2: Panel Mixed-Effects Regional Trajectories & Tuition Burden
# ==============================================================================
pred_grid <- expand_grid(year_c = 0:3, region = factor(c("East","Central","West","Northeast"), levels = c("East","Central","West","Northeast"))) %>%
  mutate(year = 2021 + year_c, z_urban = 0, z_inc = 0, z_pop = 0, z_rd = 0, z_fisc = 0)
pred_with_se <- function(mod, newdata) {
  X <- model.matrix(delete.response(terms(mod)), newdata)
  fit <- as.numeric(X %*% fixef(mod))
  se  <- sqrt(diag(X %*% as.matrix(vcov(mod)) %*% t(X)))
  newdata %>% mutate(fit = fit, lo = fit - 1.96 * se, hi = fit + 1.96 * se)
}
pr_hve <- pred_with_se(ws$m_hve_final, pred_grid)

ed2a <- ggplot(pr_hve, aes(x = year, y = fit, colour = region, fill = region)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.12, colour = NA) +
  geom_line(linewidth = 0.95) + geom_point(size = 2.0) +
  scale_colour_manual(values = PAL_REG, name = "Macro-region") + scale_fill_manual(values = PAL_REG, name = "Macro-region") +
  scale_x_continuous(breaks = 2021:2024) +
  labs(tag = "a", title = "Panel mixed-effects trajectories: HVE share (2021–2024)",
       subtitle = "n = 124; Marginal R² = 0.732, Conditional R² = 0.972; Northeast -17.2 pp (P = 0.007)",
       x = "Year", y = "Marginal predicted HVE share (%)") +
  theme_nat(base_size = 8.1) + theme(legend.position = "bottom")

ed2b <- ggplot(arch_df, aes(x = pop_10k / 1000, y = edu_tuition_share_pct)) +
  geom_smooth(method = "lm", colour = PAL$steel, fill = PAL$ice, alpha = 0.35, linewidth = 0.9) +
  geom_point(aes(colour = archetype_en), size = 2.8, alpha = 0.88) +
  geom_point(data = filter(arch_df, prov == "河南"), size = 3.8, shape = 21, fill = NA, colour = PAL$henan, stroke = 1.3) +
  geom_text_repel(
    data = filter(arch_df, prov %in% c("广东","河南","湖北","湖南","山东","四川","江苏","北京","上海","西藏","青海","新疆","河北")),
    aes(label = prov_en, fontface = if_else(prov == "河南", "bold", "plain")),
    size = 2.2, max.overlaps = 18, seed = 12, bg.color = "white", bg.r = 0.13, show.legend = FALSE
  ) +
  annotate("text", x = 1.0, y = 21.8, label = "Controlled beta = +2.70 pp/SD\n(P = 0.001, Adj. R² = 0.664)\nHenan: 18.7% (#2 nationally)",
           size = 2.25, colour = PAL$henan, hjust = 0, vjust = 1, fontface = "bold", lineheight = 0.95) +
  scale_colour_manual(values = PAL_ARCH, name = NULL) +
  labs(tag = "b", title = "Population scale & household tuition shift (2023)",
       subtitle = "Populous provinces offload public fiscal pressure onto private/household tuition",
       x = "Resident population (10 millions, 2024)", y = "Household tuition share of total education funding (%)") +
  theme_nat(base_size = 8.1) + theme(legend.position = "bottom", legend.text = element_text(size = 6.7)) +
  guides(colour = guide_legend(nrow = 2))

ed_fig2 <- (ed2a | ed2b) + plot_layout(widths = c(1, 1.08))
save_trio(ed_fig2, "ED_Fig2_Panel_and_Tuition_Shift_v2", width_in = 11.2, height_in = 5.4)

cat("\n=== ALL V2 8 MAIN FIGURES + 2 EXTENDED FIGURES EXPORTED IN TRIO ===\n")
