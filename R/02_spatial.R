# ============================================================
# Scientific question / 科学问题:
#   职业教育的规模结构与办学条件在省际呈现何种空间格局？是否存在空间集聚、
#   区域差距是在收敛还是发散？差距主要来自四大区域之间还是区域内部？
#   Spatial pattern, clustering and convergence of provincial TVET indicators.
# Input / 输入: data/panel_province_2017_2024.csv; 审图号底图 GS(2024)0650
# Workflow / 流程: 1 地图 2 全局Moran's I(置换检验) 3 LISA 4 Theil 分解 5 σ/β 收敛
# Key assumptions / 关键假设: Queen 邻接（海南与广东人为相连）；行标准化权重
# Packages / 主要包: sf, spdep, ggplot2
# Output / 输出: results/spatial_*.csv; Fig2_spatial_maps; Fig3_inequality_convergence
# ============================================================
source("R/00_setup.R")
suppressPackageStartupMessages(library(spdep))
select <- dplyr::select
P <- read_csv("data/panel_province_2017_2024.csv", show_col_types = FALSE)
IND <- c(vg_ratio_enroll = "中职占高中阶段招生比例", hv_per_10k = "每万人高职（专科）在校生",
         sv_equip_per_stu = "中职生均教学仪器设备值（元）", sv_stu_teacher = "中职生师比",
         ext_teacher_ratio = "校外教师与行业导师/专任教师")

# ---- 1. 空间权重 / spatial weights ----
BM <- load_basemap()
pv <- BM$prov |> filter(region %in% unique(P$region)) |> arrange(match(region, sort(unique(P$region))))
nb <- suppressWarnings(poly2nb(pv, queen = TRUE, snap = 5000))  # 海南无陆地邻接，下面手动处理
hn <- which(pv$region == "海南"); gd <- which(pv$region == "广东")
nb[[hn]] <- as.integer(gd); nb[[gd]] <- sort(unique(c(nb[[gd]], hn)))
lw <- nb2listw(nb, style = "W")

# ---- 2. 全局 Moran's I（999 次置换）/ global Moran's I by year ----
moran_one <- function(v, yr) {
  x <- P[P$year == yr, ] |> arrange(match(region, pv$region)) |> pull(v)
  m <- moran.mc(x, lw, nsim = 999); tibble(var = v, year = yr, I = unname(m$statistic), p = m$p.value)
}
grid <- expand_grid(var = names(IND), year = 2017:2024)
mor <- purrr::map2_dfr(grid$var, grid$year, moran_one)
write_csv(mor, "results/spatial_moran_global.csv")

# ---- 3. LISA (2024) / local Moran ----
lisa_for <- function(v, yr = 2024) {
  x <- P |> filter(year == yr) |> arrange(match(region, pv$region)) |> pull(v)
  lm_ <- localmoran_perm(x, lw, nsim = 999)
  z <- as.numeric(scale(x)); lag_z <- lag.listw(lw, z)
  q <- case_when(z > 0 & lag_z > 0 ~ "高—高", z < 0 & lag_z < 0 ~ "低—低",
                 z > 0 & lag_z < 0 ~ "高—低", TRUE ~ "低—高")
  tibble(region = pv$region, value = x, Ii = lm_[, "Ii"], p = lm_[, "Pr(z != E(Ii)) Sim"],
         cluster = ifelse(lm_[, "Pr(z != E(Ii)) Sim"] < 0.05, q, "不显著"))
}
lisa_vg <- lisa_for("vg_ratio_enroll"); lisa_hv <- lisa_for("hv_per_10k")
write_csv(bind_rows(lisa_vg |> mutate(var = "vg_ratio_enroll"), lisa_hv |> mutate(var = "hv_per_10k")),
          "results/spatial_lisa_2024.csv")

# ---- 4. Theil 指数分解（人口加权）/ population-weighted Theil decomposition ----
theil_dec <- function(df, v) {
  d <- df |> mutate(w = pop_10k / sum(pop_10k), x = .data[[v]], mu = sum(w * x))
  T <- sum(d$w * (d$x / d$mu) * log(d$x / d$mu))
  g <- d |> group_by(region4) |> summarise(wg = sum(w), mug = sum(w * x) / sum(w),
            Tg = sum((w / sum(w)) * (x / mug) * log(x / mug)), .groups = "drop") |>
    mutate(sg = wg * mug / d$mu[1])
  Tb <- sum(g$sg * log(g$mug / d$mu[1])); Tw <- sum(g$sg * g$Tg)
  tibble(T = T, between = Tb, within = Tw)
}
g2 <- expand_grid(var = c("hv_per_10k", "sv_equip_per_stu", "vg_ratio_enroll", "sv_per_10k"), year = 2017:2024)
th <- purrr::map2_dfr(g2$var, g2$year, function(v, yr) theil_dec(P[P$year == yr, ], v) |> mutate(var = v, year = yr)) |>
  mutate(between_share = between / T)
stopifnot(all(abs(th$between + th$within - th$T) < 1e-10))   # 分解恒等式 / identity check
write_csv(th, "results/spatial_theil.csv")

# ---- 5. σ 收敛与 β 收敛 / sigma & beta convergence ----
sig <- P |> group_by(year) |> summarise(across(all_of(names(IND)), ~ sd(.x) / mean(.x))) |>
  pivot_longer(-year, names_to = "var", values_to = "CV")
write_csv(sig, "results/spatial_sigma_cv.csv")
beta_df <- P |> filter(year %in% c(2017, 2024)) |> select(region, region4, year, sv_equip_per_stu, hv_per_10k) |>
  pivot_wider(names_from = year, values_from = c(sv_equip_per_stu, hv_per_10k)) |>
  mutate(g_equip = (log(sv_equip_per_stu_2024) - log(sv_equip_per_stu_2017)) / 7,
         l0_equip = log(sv_equip_per_stu_2017),
         g_hv = (log(hv_per_10k_2024) - log(hv_per_10k_2017)) / 7, l0_hv = log(hv_per_10k_2017))
b_equip <- lm(g_equip ~ l0_equip, beta_df); b_hv <- lm(g_hv ~ l0_hv, beta_df)
# 稳健标准误 HC3 / robust SE
rob <- function(m) { V <- sandwich::vcovHC(m, type = "HC3"); lmtest::coeftest(m, V) }
sink("results/spatial_beta_convergence.txt")
cat("β-convergence, 中职生均仪器设备值 (2017–2024 年均对数增长 ~ 初始对数水平):\n"); print(rob(b_equip))
cat("R2 =", summary(b_equip)$r.squared, "; half-life (yrs) =", log(2) / (-log(1 + 7 * coef(b_equip)[2]) / 7), "\n\n")
cat("β-convergence, 每万人高职在校生:\n"); print(rob(b_hv)); cat("R2 =", summary(b_hv)$r.squared, "\n")
sink()

# ================= 图 2：空间格局 / Figure 2 =================
d24 <- P |> filter(year == 2024)
d17 <- P |> filter(year == 2017) |> select(region, vg17 = vg_ratio_enroll)
dchg <- d24 |> left_join(d17, by = "region") |> mutate(dvg = (vg_ratio_enroll - vg17) * 100)
seqs <- function(pal, lab = waiver(), lim = NULL) scale_fill_distiller(palette = pal, direction = 1, na.value = "grey88",
                                                    labels = lab, limits = lim, guide = guide_colourbar(barheight = unit(18, "mm")))
mA <- china_map(d24, "vg_ratio_enroll", "a  中职占高中阶段招生比例（2024）", seqs("Blues", percent_format(1)), NULL)
mB <- china_map(d24, "hv_per_10k", "b  每万人高职（专科）在校生（2024）", seqs("Oranges"), "人/万人")
mC <- china_map(d24 |> mutate(e = sv_equip_per_stu / 1000), "e", "c  中职生均教学仪器设备值（2024）",
                scale_fill_distiller(palette = "Greens", direction = 1, trans = "log10", breaks = c(5, 10, 20, 40, 70),
                                     na.value = "grey88", guide = guide_colourbar(barheight = unit(18, "mm"))), "千元（对数）")
lim <- max(abs(dchg$dvg)); 
mD <- china_map(dchg, "dvg", "d  中职招生比例变化（2017→2024）",
                scale_fill_distiller(palette = "RdBu", direction = 1, limits = c(-lim, lim), na.value = "grey88",
                                     guide = guide_colourbar(barheight = unit(18, "mm"))), "百分点")
fig2 <- (mA | mB) / (mC | mD)
save_fig(with_src(fig2, "prov"), "Fig2_spatial_maps", 183, 150)

# ================= 图 3：不平等与收敛 / Figure 3 =================
lab_s <- c(vg_ratio_enroll = "中职招生比例", hv_per_10k = "万人高职在校生", sv_equip_per_stu = "中职生均设备值",
           sv_stu_teacher = "中职生师比", ext_teacher_ratio = "校外/行业教师比")
cols_s <- c(vg_ratio_enroll = PAL[["sv"]], hv_per_10k = PAL[["hv"]], sv_equip_per_stu = PAL[["tech"]],
            sv_stu_teacher = PAL[["vu"]], ext_teacher_ratio = PAL[["extra"]])
sig_end <- sig |> filter(year == 2024)
f3a <- ggplot(sig, aes(year, CV, colour = var)) + geom_line(linewidth = 0.7) + geom_point(size = 1.1) +
  geom_text(data = sig_end, aes(label = lab_s[var]), hjust = 0, nudge_x = 0.15, size = 2.1, family = FONT) +
  scale_colour_manual(values = cols_s, guide = "none") +
  scale_x_continuous(breaks = seq(2017, 2024, 1), labels = function(x) ifelse(x %% 2 == 1, x, "")) +
  coord_cartesian(xlim = c(2017, 2024), clip = "off") +
  labs(x = NULL, y = "省际变异系数（CV）", title = "σ 收敛：省际离散度", tag = "a") + theme_pub() +
  theme(plot.margin = margin(5.5, 60, 5.5, 5.5))

th_long <- th |> filter(var %in% c("sv_equip_per_stu", "hv_per_10k")) |>
  select(var, year, `区域间` = between, `区域内` = within) |> pivot_longer(c(`区域间`, `区域内`))
f3b <- ggplot(th_long, aes(factor(year), value, fill = name)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.2) +
  facet_wrap(~ factor(lab_s[var], levels = c("中职生均设备值", "万人高职在校生")), scales = "free_y") +
  scale_fill_manual(values = c(`区域间` = PAL[["vu"]], `区域内` = "grey70"), name = "Theil 分解") +
  scale_x_discrete(breaks = c("2017", "2020", "2024")) +
  labs(x = NULL, y = "Theil 指数（人口加权）", title = "差距主要来自四大区域内部", tag = "b") +
  theme_pub() + theme(legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, -4, 0))

f3c <- ggplot(beta_df, aes(l0_equip, g_equip * 100)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey25", fill = "grey85", linewidth = 0.5) +
  geom_point(aes(fill = region4), shape = 21, size = 2, colour = "white", stroke = 0.3) +
  ggrepel::geom_text_repel(aes(label = region), size = 1.9, family = FONT, segment.size = 0.15, max.overlaps = 12) +
  scale_fill_manual(values = REG4_COL, name = NULL) +
  labs(x = "2017 年中职生均设备值（对数）", y = "2017–2024 年均增长率（%）", title = "β 收敛：生均设备值",
       subtitle = sprintf("斜率 = %.3f（HC3 稳健 p = %.3f）", coef(b_equip)[2], rob(b_equip)[2, 4]), tag = "c") +
  theme_pub() + theme(legend.position = c(0.85, 0.85))

mor_p <- mor |> mutate(sig = cut(p, c(-Inf, 0.05, 0.1, Inf), labels = c("p<0.05", "p<0.10", "n.s.")))
f3d <- ggplot(mor_p, aes(year, I, colour = var)) +
  geom_hline(yintercept = -1 / 30, linetype = "22", linewidth = 0.3, colour = "grey50") +
  annotate("text", x = 2017, y = -1 / 30 - 0.025, label = "E(I) = −1/30", hjust = 0, size = 2, family = FONT, colour = "grey40") +
  geom_line(linewidth = 0.6) + geom_point(aes(shape = sig), size = 1.7, fill = "white") +
  scale_shape_manual(values = c("p<0.05" = 16, "p<0.10" = 15, "n.s." = 1), name = "置换检验") +
  scale_colour_manual(values = cols_s, labels = lab_s, name = NULL) +
  scale_x_continuous(breaks = 2017:2024, labels = function(x) ifelse(x %% 2 == 1, x, "")) +
  labs(x = NULL, y = "全局 Moran's I", title = "空间依赖总体较弱", subtitle = "Queen 邻接，999 次置换", tag = "d") +
  theme_pub() + theme(legend.position = "right", legend.key.size = unit(2.6, "mm"))
fig3 <- (f3a | f3b) / (f3c | f3d)
save_fig(with_src(fig3, "prov"), "Fig3_inequality_convergence", 183, 150)
print(mor |> filter(year %in% c(2017, 2024))); print(th |> filter(year %in% c(2017, 2024)))
print(table(lisa_vg$cluster)); print(lisa_vg |> filter(cluster != "不显著"))
