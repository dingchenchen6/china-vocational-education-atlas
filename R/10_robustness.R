# ============================================================
# Scientific question / 科学问题:
#   主要结论是否依赖于口径、空间权重、变量时序、特殊省份与验证方式等分析选择？
#   Are the main conclusions robust to caliber, spatial weights, lag structure,
#   influential provinces and validation design? Model diagnostics included.
# Input / 输入: results/national_series_harmonised.csv; data/panel_province_2017_2024.csv
# Workflow / 流程: R1 分段回归（教育部口径） R2 LMDI（教育部口径） R3 Moran（k 近邻权重）
#   R4 固定效应（滞后一期、区域×年份 FE） R5 方差分解（剔除直辖市与西藏）
#   R6 残差空间自相关 R7 VIF 多重共线性 R8 Holm 多重比较校正 R9 随机 10 折 vs 留一省 CV
#   R10 β 收敛（剔除京沪）
# Output / 输出: results/robustness_*.csv; results/robustness_summary.csv
# Key assumptions / 关键假设: 同主分析；所有检验为探索性稳健性检查，非预注册
# ============================================================
source("R/00_setup.R")
suppressPackageStartupMessages({ library(segmented); library(spdep); library(fixest); library(ranger) })
select <- dplyr::select
set.seed(20261129)
N <- read_csv("results/national_series_harmonised.csv", show_col_types = FALSE)
P <- read_csv("data/panel_province_2017_2024.csv", show_col_types = FALSE) |>
  mutate(y_vg = qlogis(vg_ratio_enroll), y_hv = log(hv_per_10k), y_eq = log(sv_equip_per_stu),
         lgdp = log(gdp_pc), cohort = junior_grad / (pop_10k * 10), ind2 = ind2_share, urban = urban_rate) |>
  arrange(region, year)
X <- c("lgdp", "ind2", "urban", "cohort")
Z <- P |> mutate(across(all_of(X), ~ (.x - mean(.x)) / sd(.x), .names = "{.col}_z"))
out <- list()

# ---- R1 分段回归（教育部口径）----
d <- N |> filter(year >= 2012)
s1 <- segmented(lm(share_sv_moe ~ year, d), seg.Z = ~year, npsi = 2, control = seg.control(n.boot = 200, seed = 1))
bp1 <- confint(s1); dv1 <- davies.test(lm(share_sv_moe ~ year, d), seg.Z = ~year)
out$R1 <- tibble(test = "R1", est = sprintf("断点 %.1f [%.1f, %.1f] 与 %.1f [%.1f, %.1f]；Davies p = %.3f", bp1[1, 1], bp1[1, 2], bp1[1, 3], bp1[2, 1], bp1[2, 2], bp1[2, 3], dv1$p.value))

# ---- R2 LMDI（教育部口径，2020–2025）----
Lm <- function(a, b) ifelse(abs(a - b) < 1e-9, a, (a - b) / (log(a) - log(b)))
l2 <- N |> filter(year >= 2020) |> transmute(year, E = sv_enroll_moe, C = junior_grad) |>
  mutate(L = Lm(E, lag(E)), cohort = L * log(C / lag(C)), rate = L * log((E / C) / lag(E / C))) |> filter(!is.na(L))
out$R2 <- tibble(test = "R2", est = sprintf("队列效应 %+.1f 万，分流率效应 %+.1f 万，净 %+.1f 万", sum(l2$cohort), sum(l2$rate), sum(l2$cohort + l2$rate)))

# ---- 空间权重 / spatial weights ----
BM <- load_basemap()
pv <- BM$prov |> filter(region %in% unique(P$region)) |> arrange(match(region, sort(unique(P$region))))
cent <- suppressWarnings(st_coordinates(st_point_on_surface(pv)))
lw_knn <- nb2listw(knn2nb(knearneigh(cent, k = 4)), style = "W")
nbq <- suppressWarnings(poly2nb(pv, queen = TRUE, snap = 5000))
hn <- which(pv$region == "海南"); gd <- which(pv$region == "广东")
nbq[[hn]] <- as.integer(gd); nbq[[gd]] <- sort(unique(c(nbq[[gd]], hn))); lw_q <- nb2listw(nbq, style = "W")
vec <- function(v, yr) P[P$year == yr, ] |> arrange(match(region, pv$region)) |> pull(v)

# ---- R3 Moran（k=4 近邻）----
inds <- c(vg_ratio_enroll = "职普比", hv_per_10k = "高职密度", sv_equip_per_stu = "生均设备", sv_stu_teacher = "生师比")
r3 <- purrr::imap_dfr(inds, function(lab, v) purrr::map_dfr(c(2017, 2024), function(yr) {
  mq <- moran.mc(vec(v, yr), lw_q, 999); mk <- moran.mc(vec(v, yr), lw_knn, 999)
  tibble(var = lab, year = yr, I_queen = mq$statistic, p_queen = mq$p.value, I_knn = mk$statistic, p_knn = mk$p.value) }))
write_csv(r3, "results/robustness_moran_knn.csv")
out$R3 <- tibble(test = "R3", est = sprintf("k 近邻权重下 Moran's I 范围 %.2f–%.2f（Queen：%.2f–%.2f），p < 0.05 的组合 %d/8",
  min(r3$I_knn), max(r3$I_knn), min(r3$I_queen), max(r3$I_queen), sum(r3$p_knn < 0.05)))

# ---- R4 固定效应：滞后一期 / 区域×年份 FE ----
Zl <- Z |> group_by(region) |> mutate(across(paste0(X, "_z"), lag, .names = "{.col}_l")) |> ungroup() |> filter(year >= 2018)
rhs_l <- paste0(X, "_z_l", collapse = " + "); rhs <- paste0(X, "_z", collapse = " + ")
fit <- function(y, f, dat) feols(as.formula(paste(y, "~", f)), data = dat, cluster = ~region)
r4 <- purrr::map_dfr(c(y_vg = "职普比", y_hv = "高职密度", y_eq = "生均设备") |> names(), function(y) {
  m0 <- fit(y, paste(rhs, "| region + year"), Z); m1 <- fit(y, paste(rhs_l, "| region + year"), Zl); m2 <- fit(y, paste(rhs, "| region + region4^year"), Z)
  tidy_ <- function(m, spec) { ct <- coeftable(m); tibble(outcome = y, spec = spec, term = sub("_z(_l)?$", "", rownames(ct)), est = ct[, 1], se = ct[, 2], p = ct[, 4], wr2 = unname(r2(m, "wr2"))) }
  bind_rows(tidy_(m0, "主模型"), tidy_(m1, "滞后一期"), tidy_(m2, "区域×年份FE")) })
write_csv(r4, "results/robustness_fe.csv")
sig_vg <- r4 |> filter(outcome == "y_vg", p < 0.05)
urb <- r4 |> filter(outcome != "y_vg", term == "urban")
out$R4 <- tibble(test = "R4", est = sprintf("职普比：三种设定下 5%% 水平显著的协变量 %d 个；城镇化对高职密度 β = %.2f/%.2f/%.2f，对生均设备 β = %.2f/%.2f/%.2f（主模型/滞后/区域×年份）",
  nrow(sig_vg), urb$est[urb$outcome == "y_hv"][1], urb$est[urb$outcome == "y_hv"][2], urb$est[urb$outcome == "y_hv"][3],
  urb$est[urb$outcome == "y_eq"][1], urb$est[urb$outcome == "y_eq"][2], urb$est[urb$outcome == "y_eq"][3]))

# ---- R5 方差分解（剔除直辖市与西藏）----
vp <- function(dat, y) { r2f <- function(f) summary(lm(as.formula(f), data = dat))$r.squared; xs <- paste(X, collapse = " + ")
  R_y <- r2f(paste(y, "~ factor(year)")); R_x <- r2f(paste(y, "~ factor(year) +", xs)); R_p <- r2f(paste(y, "~ factor(year) + region")); R_f <- r2f(paste(y, "~ factor(year) + region +", xs))
  c(prov = R_f - R_x, cov = R_f - R_p) }
sub <- P |> filter(!region %in% c("北京", "天津", "上海", "重庆", "西藏"))
r5 <- tibble(sample = c("全样本(31)", "剔除直辖市与西藏(26)"), prov = c(vp(P, "y_vg")["prov"], vp(sub, "y_vg")["prov"]), cov = c(vp(P, "y_vg")["cov"], vp(sub, "y_vg")["cov"]))
write_csv(r5, "results/robustness_varpart.csv")
out$R5 <- tibble(test = "R5", est = sprintf("职普比省份 FE 独有解释 %.1f%%（全样本 %.1f%%），协变量独有 %.1f%%", r5$prov[2] * 100, r5$prov[1] * 100, r5$cov[2] * 100))

# ---- R6 残差空间自相关 ----
r6 <- purrr::map_dfr(c("y_vg", "y_hv", "y_eq"), function(y) { m <- fit(y, paste(rhs, "| region + year"), Z)
  e <- Z |> mutate(res = resid(m)) |> filter(year == 2024) |> arrange(match(region, pv$region)) |> pull(res)
  mm <- moran.mc(e, lw_q, 999); tibble(outcome = y, I = mm$statistic, p = mm$p.value) })
write_csv(r6, "results/robustness_residual_moran.csv")
out$R6 <- tibble(test = "R6", est = sprintf("2024 年残差 Moran's I：职普比 %.2f（p = %.2f），高职密度 %.2f（p = %.2f），生均设备 %.2f（p = %.2f）", r6$I[1], r6$p[1], r6$I[2], r6$p[2], r6$I[3], r6$p[3]))

# ---- R7 VIF ----
vif <- sapply(X, function(v) { r2 <- summary(lm(as.formula(paste(v, "~", paste(setdiff(X, v), collapse = "+"))), P))$r.squared; 1 / (1 - r2) })
write_csv(tibble(var = names(vif), vif = vif), "results/robustness_vif.csv")
out$R7 <- tibble(test = "R7", est = sprintf("VIF：人均GDP %.1f，二产占比 %.1f，城镇化 %.1f，队列压力 %.1f", vif[1], vif[2], vif[3], vif[4]))

# ---- R8 Holm 多重比较校正（主模型 24 个系数）----
ct <- read_csv("results/drivers_fe_coefficients.csv", show_col_types = FALSE) |> mutate(p_holm = p.adjust(p, "holm"))
write_csv(ct, "results/robustness_holm.csv")
out$R8 <- tibble(test = "R8", est = sprintf("24 个系数中原始 p<0.05 有 %d 个，Holm 校正后仍显著 %d 个：%s", sum(ct$p < 0.05), sum(ct$p_holm < 0.05),
  paste(with(ct[ct$p_holm < 0.05, ], paste0(outcome, "/", spec, "/", term)), collapse = "；")))

# ---- R9 随机 10 折 vs 留一省 CV ----
cv_r2 <- function(y, folds) { dat <- P |> select(region, year, all_of(c(y, X))); pred <- numeric(nrow(dat))
  for (f in unique(folds)) { tr <- folds != f
    m <- ranger(as.formula(paste(y, "~", paste(c(X, "year"), collapse = "+"))), data = dat[tr, ], num.trees = 500, seed = 1)
    pred[!tr] <- predict(m, dat[!tr, ])$predictions }
  1 - sum((dat[[y]] - pred)^2) / sum((dat[[y]] - mean(dat[[y]]))^2) }
rnd <- sample(rep(1:10, length.out = nrow(P)))
r9 <- tibble(outcome = c("y_vg", "y_hv", "y_eq"),
             random10 = sapply(outcome, cv_r2, folds = rnd), lopo = sapply(outcome, cv_r2, folds = as.integer(factor(P$region))))
write_csv(r9, "results/robustness_cv.csv")
out$R9 <- tibble(test = "R9", est = sprintf("职普比：随机 10 折 R² = %.2f，留一省 R² = %.2f；生均设备：%.2f vs %.2f", r9$random10[1], r9$lopo[1], r9$random10[3], r9$lopo[3]))

# ---- R10 β 收敛（剔除京沪）----
b <- P |> filter(year %in% c(2017, 2024), !region %in% c("北京", "上海")) |> select(region, year, sv_equip_per_stu) |>
  pivot_wider(names_from = year, values_from = sv_equip_per_stu, names_prefix = "e") |> mutate(g = (log(e2024) - log(e2017)) / 7, l0 = log(e2017))
mb <- lm(g ~ l0, b); rb <- lmtest::coeftest(mb, sandwich::vcovHC(mb, "HC3"))
out$R10 <- tibble(test = "R10", est = sprintf("剔除京沪后 β = %.3f（HC3 p = %.3f，n = 29）", rb[2, 1], rb[2, 4]))

res <- bind_rows(out)
write_csv(res, "results/robustness_summary.csv"); print(res$est); print(r3); print(r9); print(vif)
