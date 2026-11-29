# ==============================================================================
# 02_advanced_models_v2.R — v2全面扩展统计建模、产教耦合协调度(CCD)、师资薪资回归与河南专题诊断
# Extended v2 Spatiotemporal Modeling, CCD, Teaching/Wage Drivers & Henan Deep-Dive
# ==============================================================================
# Scientific question / 科学问题:
#   1. 31省“职业教育供给与质量(U1)”与“区域产业与薪酬引力(U2)”的耦合协调度(CCD)格局如何?
#   2. 哪些制度、财政与人口因素主导了高校师资高级职称密度与区域制造业私营薪酬分化?
#   3. 2010–2024年职教核心对口行业私营工资呈现怎样的15年回报分化?
#   4. 河南省在全国31省及中部/东部标杆中的精准坐标、五重锁定量化证据与生源冲击斜率如何?
# Objective / 分析目标:
#   完整执行v1核心模型并新增 CCD 产教耦合协调模型(熵权vs等权敏感性)、师资与制造业薪资回归、
#   15年行业工资CAGR分析及河南省14维全国排名/百分位/标杆对标诊断。
# Input data / 输入数据: data_clean/*.csv & 自然资源部标准底图 GS(2024)0650
# Expected output / 预期输出: results/*_v2.csv, tab_model_v2_*.html, models_workspace_v2.rds
# Main packages / 主要包: dplyr, tidyr, readr, sf, spdep, vegan, mgcv, lme4, DHARMa, car, broom, sjPlot, cluster
# Output directory / 输出路径: /Users/dingchenchen/职业教育/vocational_edu_agy_v2/results
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(sf)
  library(spdep)
  library(vegan)
  library(mgcv)
  library(lme4)
  library(DHARMa)
  library(car)
  library(broom)
  library(sjPlot)
  library(cluster)
})

set.seed(20261129)

ROOT      <- "/Users/dingchenchen/职业教育/vocational_edu_agy_v2"
DIR_CLEAN <- file.path(ROOT, "data_clean")
DIR_RES   <- file.path(ROOT, "results")

nat_ts    <- read_csv(file.path(DIR_CLEAN, "national_timeseries_2000_2025.csv"), show_col_types = FALSE)
panel_31  <- read_csv(file.path(DIR_CLEAN, "provincial_panel_2021_2024.csv"),    show_col_types = FALSE)
master_v2 <- read_csv(file.path(DIR_CLEAN, "provincial_master_v2_2024.csv"),     show_col_types = FALSE)
ind_wages <- read_csv(file.path(DIR_CLEAN, "industry_private_wages_2010_2024.csv"), show_col_types = FALSE)
henan_ts  <- read_csv(file.path(DIR_CLEAN, "henan_timeseries_2021_2025.csv"),    show_col_types = FALSE)
henan_zsb <- read_csv(file.path(DIR_CLEAN, "henan_zsb_2023_2025.csv"),           show_col_types = FALSE)
henan_fnd <- read_csv(file.path(DIR_CLEAN, "henan_funding_compare.csv"),         show_col_types = FALSE)

# ------------------------------------------------------------------------------
# MODULE 1: 全国 GAM 非线性趋势 & 2025–2036 人口队列推移预测
# ------------------------------------------------------------------------------
gam_sve <- gam(sve_share_hs_total_adm ~ s(year, k = 10), data = nat_ts, method = "REML")
gam_hve <- gam(hve_voc_share_he_adm   ~ s(year, k = 10), data = nat_ts, method = "REML")
gam_tec <- gam(tech_share_in_sve_adm  ~ s(year, k = 8),  data = nat_ts, method = "REML")

nat_gam_pred <- nat_ts %>%
  select(year, sve_share_hs_total_adm, sve_share_hs_moe_adm, hve_voc_share_he_adm, tech_share_in_sve_adm) %>%
  mutate(
    sve_gam_fit = as.numeric(predict(gam_sve, newdata = nat_ts)),
    sve_gam_se  = as.numeric(predict(gam_sve, newdata = nat_ts, se.fit = TRUE)$se.fit),
    hve_gam_fit = as.numeric(predict(gam_hve, newdata = nat_ts)),
    hve_gam_se  = as.numeric(predict(gam_hve, newdata = nat_ts, se.fit = TRUE)$se.fit)
  )
write_csv(nat_gam_pred, file.path(DIR_RES, "national_gam_trends.csv"))

coh_hist <- nat_ts %>%
  select(year, preschool_adm, primary_adm, junior_adm, gen_hs_adm, sve_total_adm, hve_assoc_adm, voc_bach_adm) %>%
  mutate(hs_total_adm = gen_hs_adm + sve_total_adm)

r_pre_pri <- mean(coh_hist$primary_adm[coh_hist$year %in% 2018:2024] / coh_hist$preschool_adm[coh_hist$year %in% 2015:2021], na.rm = TRUE)
r_pri_jr  <- mean(coh_hist$junior_adm[coh_hist$year %in% 2018:2024]  / coh_hist$primary_adm[coh_hist$year %in% 2012:2018], na.rm = TRUE)
r_jr_hs   <- mean(coh_hist$hs_total_adm[coh_hist$year %in% 2020:2024]/ coh_hist$junior_adm[coh_hist$year %in% 2017:2021], na.rm = TRUE)
r_hs_hve  <- mean((coh_hist$hve_assoc_adm[coh_hist$year %in% 2021:2024] + coalesce(coh_hist$voc_bach_adm[coh_hist$year %in% 2021:2024], 0)) /
                  coh_hist$hs_total_adm[coh_hist$year %in% 2018:2021], na.rm = TRUE)

cohort_fc <- tibble(year = 2015:2036) %>% left_join(coh_hist, by = "year")
for (y in 2025:2027) cohort_fc$primary_adm[cohort_fc$year == y] <- cohort_fc$preschool_adm[cohort_fc$year == y - 3] * r_pre_pri
for (y in 2025:2033) cohort_fc$junior_adm[cohort_fc$year == y]  <- cohort_fc$primary_adm[cohort_fc$year == y - 6] * r_pri_jr
cohort_fc$hs_total_adm[cohort_fc$year == 2025] <- 1074.9 + 526.5
for (y in 2026:2036) cohort_fc$hs_total_adm[cohort_fc$year == y] <- cohort_fc$junior_adm[cohort_fc$year == y - 3] * r_jr_hs

cohort_fc <- cohort_fc %>%
  mutate(
    is_forecast = year >= 2026,
    hve_total_obs = if_else(year <= 2025, hve_assoc_adm + coalesce(voc_bach_adm, 0), NA_real_),
    hs_lag3 = lag(hs_total_adm, 3),
    hve_proj_base = if_else(year >= 2026, hs_lag3 * r_hs_hve, hve_total_obs),
    hve_proj_low  = if_else(year >= 2026, hs_lag3 * r_hs_hve * 0.90, NA_real_),
    hve_proj_high = if_else(year >= 2026, hs_lag3 * r_hs_hve * 1.10, NA_real_),
    sve_proj_base = if_else(year >= 2026, hs_total_adm * (526.5 / 1601.4), sve_total_adm),
    sve_proj_high = if_else(year >= 2026, hs_total_adm * 0.38, NA_real_),
    sve_proj_low  = if_else(year >= 2026, hs_total_adm * 0.25, NA_real_)
  )
write_csv(cohort_fc, file.path(DIR_RES, "cohort_forecast_2025_2036.csv"))

# ------------------------------------------------------------------------------
# MODULE 2: 产教耦合协调度模型 (CCD: Entropy-Weighted vs Equal-Weighted Sensitivity)
# Coupling Coordination Degree: VET Supply & Quality (U1) vs Industry & Wage Pull (U2)
# ------------------------------------------------------------------------------
cat("\n=== MODULE 2: Industry-VET Coupling Coordination Degree (CCD) ===\n")

norm_pos <- function(x) { (x - min(x)) / (max(x) - min(x)) * 0.98 + 0.01 }
norm_neg <- function(x) { (max(x) - x) / (max(x) - min(x)) * 0.98 + 0.01 }

entropy_weights <- function(M) {
  P <- sweep(M, 2, colSums(M), "/")
  k <- 1 / log(nrow(M))
  e <- -k * colSums(P * log(P))
  d <- 1 - e
  d / sum(d)
}

# U1: 职业教育供给与质量子系统 (5项)
U1_mat <- cbind(
  hve_share   = norm_pos(master_v2$hve_share_adm),
  sve_density = norm_pos(master_v2$sve_per_10k_pop),
  adv_title   = norm_pos(master_v2$he_adv_title_pct),
  teacher_ok  = norm_neg(master_v2$str_sve_2024),       # 生师比越低师资条件越优
  voc_bach    = norm_pos(master_v2$voc_bach_share)
)
w1_ent <- entropy_weights(U1_mat)

# U2: 区域产业与薪酬引力子系统 (5项)
U2_mat <- cbind(
  sec_ind     = norm_pos(master_v2$sec_ind_pct),
  rd_int      = norm_pos(master_v2$ind_rd_intensity_pct),
  mfg_wage    = norm_pos(master_v2$wage_priv_mfg_mo),
  fiscal_cap  = norm_pos(master_v2$fiscal_self_suff_pct),
  urban       = norm_pos(master_v2$urban_pct)
)
w2_ent <- entropy_weights(U2_mat)

U1_ent <- as.numeric(U1_mat %*% w1_ent)
U2_ent <- as.numeric(U2_mat %*% w2_ent)
U1_eq  <- rowMeans(U1_mat)
U2_eq  <- rowMeans(U2_mat)

C_ent <- 2 * sqrt(U1_ent * U2_ent) / (U1_ent + U2_ent)
T_ent <- 0.5 * U1_ent + 0.5 * U2_ent
D_ent <- sqrt(C_ent * T_ent)

C_eq  <- 2 * sqrt(U1_eq * U2_eq) / (U1_eq + U2_eq)
T_eq  <- 0.5 * U1_eq + 0.5 * U2_eq
D_eq  <- sqrt(C_eq * T_eq)

cat(sprintf("CCD Entropy vs Equal-Weight Spearman rho = %.4f (p = %.2e)\n",
            cor(D_ent, D_eq, method = "spearman"), cor.test(D_ent, D_eq, method = "spearman")$p.value))
cat("U1 entropy weights:", paste(sprintf("%s=%.3f", names(w1_ent), w1_ent), collapse=", "), "\n")
cat("U2 entropy weights:", paste(sprintf("%s=%.3f", names(w2_ent), w2_ent), collapse=", "), "\n")

master_v2 <- master_v2 %>%
  mutate(
    U1_vet_sys = U1_ent,
    U2_ind_sys = U2_ent,
    ccd_C      = C_ent,
    ccd_D      = D_ent,
    ccd_D_eq   = D_eq,
    ccd_diff_U1_U2 = U1_ent - U2_ent,
    ccd_grade = case_when(
      ccd_D >= 0.70 ~ "High Coordination (>=0.70)",
      ccd_D >= 0.60 ~ "Moderate Coordination (0.60-0.70)",
      ccd_D >= 0.50 ~ "Marginal Coordination (0.50-0.60)",
      TRUE          ~ "Misaligned / Strained (<0.50)"
    ),
    ccd_balance = case_when(
      ccd_diff_U1_U2 >  0.08 ~ "VET-Ahead / Industry-Lagging",
      ccd_diff_U1_U2 < -0.08 ~ "Industry-Ahead / VET-Lagging",
      TRUE                   ~ "Synchronized"
    )
  )

cat("\nTop 5 & Bottom 5 CCD provinces + Henan:\n")
print(master_v2 %>% arrange(desc(ccd_D)) %>% select(prov, U1_vet_sys, U2_ind_sys, ccd_D, ccd_diff_U1_U2, ccd_balance) %>%
        mutate(rank = row_number()) %>% filter(rank <= 5 | rank >= 27 | prov == "河南"))

# ------------------------------------------------------------------------------
# MODULE 3: 空间权重、Moran's I (含CCD/师资/薪酬)、LISA、Theil 与 PCA/Ward 生态型
# ------------------------------------------------------------------------------
cat("\n=== MODULE 3: Spatial Autocorrelation, LISA, Theil & Archetypes ===\n")

source(path.expand("~/Documents/china-camera-trap-synthesis/R/china_std_map.R"))
L_map <- cn_load()
prov_sf <- L_map$prov %>%
  filter(NAME %in% master_v2$prov) %>%
  group_by(NAME) %>% summarise(geometry = st_union(geometry), .groups = "drop") %>%
  right_join(master_v2, by = c("NAME" = "prov")) %>% st_as_sf()

nb_q <- poly2nb(prov_sf, queen = TRUE)
idx_hn <- which(prov_sf$NAME == "海南"); idx_gd <- which(prov_sf$NAME == "广东")
if (length(nb_q[[idx_hn]]) == 1 && nb_q[[idx_hn]][1] == 0L) {
  nb_q[[idx_hn]] <- as.integer(idx_gd)
  nb_q[[idx_gd]] <- sort(unique(c(nb_q[[idx_gd]], as.integer(idx_hn))))
}
lw_q    <- nb2listw(nb_q, style = "W")
lw_knn4 <- nb2listw(knn2nb(knearneigh(st_coordinates(st_centroid(st_geometry(prov_sf))), k = 4)), style = "W")

moran_vars <- c("sve_share_adm", "hve_share_adm", "str_sve_2024", "voc_bach_share",
                "ccd_D", "he_adv_title_pct", "wage_priv_mfg_mo", "pri_chg_21_24_pct")
moran_tbl <- bind_rows(lapply(moran_vars, function(v) {
  x <- prov_sf[[v]]
  mc_q   <- moran.mc(x, lw_q, nsim = 9999)
  mc_knn <- moran.mc(x, lw_knn4, nsim = 9999)
  tibble(variable = v, moran_I_queen = as.numeric(mc_q$statistic), p_queen_mc = mc_q$p.value,
         moran_I_knn4 = as.numeric(mc_knn$statistic), p_knn4_mc = mc_knn$p.value,
         mean_val = mean(x), sd_val = sd(x), cv_pct = sd(x) / abs(mean(x)) * 100)
}))
write_csv(moran_tbl, file.path(DIR_RES, "spatial_moran_summary_v2.csv"))
print(moran_tbl)

calc_lisa <- function(x, lw, var_name) {
  lm_res <- localmoran(x, lw, alternative = "two.sided")
  z_x <- as.numeric(scale(x)); lag_z <- lag.listw(lw, z_x); pval <- lm_res[, 5]
  quad <- case_when(
    pval >= 0.10 ~ "Not Significant",
    z_x >= 0 & lag_z >= 0 ~ "High-High",
    z_x <  0 & lag_z <  0 ~ "Low-Low",
    z_x >= 0 & lag_z <  0 ~ "High-Low",
    z_x <  0 & lag_z >= 0 ~ "Low-High"
  )
  tibble(prov = prov_sf$NAME, variable = var_name, value = x, z_score = z_x,
         spatial_lag_z = lag_z, local_I = lm_res[, 1], p_value = pval, lisa_cluster = quad)
}
lisa_all <- bind_rows(
  calc_lisa(prov_sf$hve_share_adm, lw_q, "hve_share_adm"),
  calc_lisa(prov_sf$ccd_D,         lw_q, "ccd_D"),
  calc_lisa(prov_sf$str_sve_2024,  lw_q, "str_sve_2024")
)
write_csv(lisa_all, file.path(DIR_RES, "lisa_clusters_v2.csv"))

# Theil 分解 (2021-2024面板 + 2024师资职称/制造业工资/CCD)
theil_decomp <- function(df, val_col, group_col = "region") {
  x <- df[[val_col]]; g <- df[[group_col]]; n <- length(x); mu <- mean(x)
  T_tot <- mean((x / mu) * log(x / mu))
  grp_df <- tibble(x = x, g = g) %>% group_by(g) %>%
    summarise(n_g = n(), mu_g = mean(x), T_g = mean((x / mean(x)) * log(x / mean(x))), .groups = "drop") %>%
    mutate(s_g = (n_g * mu_g) / (n * mu))
  T_between <- sum(grp_df$s_g * log(grp_df$mu_g / mu))
  T_within  <- sum(grp_df$s_g * grp_df$T_g)
  tibble(theil_total = T_tot, theil_between = T_between, theil_within = T_within,
         between_share_pct = T_between / T_tot * 100, within_share_pct = T_within / T_tot * 100)
}
theil_panel <- bind_rows(lapply(2021:2024, function(yr) {
  d_yr <- panel_31 %>% filter(year == yr)
  bind_rows(lapply(c("sve_share_adm","hve_share_adm","sve_str_calc","hve_per_10k_pop","sve_per_10k_pop"), function(m) {
    theil_decomp(d_yr, m) %>% mutate(year = yr, metric = m, .before = 1)
  }))
}))
theil_2024_ext <- bind_rows(lapply(c("he_senior_pct", "he_adv_title_pct", "wage_priv_mfg_mo", "ccd_D"), function(m) {
  theil_decomp(master_v2, m) %>% mutate(year = 2024L, metric = m, .before = 1)
}))
theil_all <- bind_rows(theil_panel, theil_2024_ext)
write_csv(theil_all, file.path(DIR_RES, "theil_decomposition_v2.csv"))

# PCA + Ward.D2 (保持与v1完全可比的8维生态型聚类)
clust_vars <- c("sve_share_adm","hve_share_adm","voc_bach_share","str_sve_2024",
                "delta_sve_share_pp","log_gdp_pc","ind_rd_intensity_pct","fiscal_self_suff_pct")
X_clust <- master_v2 %>% select(all_of(clust_vars)) %>% scale()
rownames(X_clust) <- master_v2$prov
pca_fit <- prcomp(X_clust, center = FALSE, scale. = FALSE)
pca_var_exp <- (pca_fit$sdev^2) / sum(pca_fit$sdev^2) * 100
hc_ward <- hclust(dist(X_clust), method = "ward.D2")
grp_raw <- cutree(hc_ward, k = 4)

arch_df <- master_v2 %>%
  mutate(cluster_raw = grp_raw, PC1 = pca_fit$x[, 1], PC2 = pca_fit$x[, 2], PC3 = pca_fit$x[, 3])
gs <- arch_df %>% group_by(cluster_raw) %>%
  summarise(mean_gdp = mean(gdp_pc_yuan), mean_str = mean(str_sve_2024), mean_sve = mean(sve_share_adm), .groups = "drop")
id_metro    <- gs$cluster_raw[which.max(gs$mean_gdp)]
id_overload <- gs$cluster_raw[which.max(gs$mean_str)]
id_shrink   <- gs$cluster_raw[which.min(gs$mean_sve)]
id_scale    <- setdiff(gs$cluster_raw, c(id_metro, id_overload, id_shrink))
label_map <- tibble(
  cluster_raw = c(id_metro, id_scale, id_shrink, id_overload),
  archetype_code = c("Type I", "Type II", "Type III", "Type IV"),
  archetype_en   = c("I. Eastern High-R&D Coupled", "II. Populous Industrial-Carrying",
                     "III. Shrinking Low-Load", "IV. High-Track Teacher-Strained"),
  archetype_cn   = c("I型：东部发达高研发耦合型", "II型：人口与区域工业承载主力型",
                     "III型：东北-西北收缩低负荷型", "IV型：西南-华南高分流师资超载型")
)
arch_df <- arch_df %>% left_join(label_map, by = "cluster_raw")
write_csv(arch_df, file.path(DIR_RES, "province_archetypes_v2.csv"))
write_csv(as_tibble(pca_fit$rotation, rownames = "variable"), file.path(DIR_RES, "pca_loadings_v2.csv"))

# ------------------------------------------------------------------------------
# MODULE 4: 生态学方差分解 (vegan::varpart) + 面板混合模型 + 扩展正交截面回归
# ------------------------------------------------------------------------------
cat("\n=== MODULE 4: VarPart, Panel Mixed Models & Extended Driver Regressions ===\n")

Y_vet  <- master_v2 %>% select(sve_share_adm, hve_share_adm, voc_bach_share, str_sve_2024, delta_sve_share_pp) %>% scale()
X_ind  <- master_v2 %>% select(sec_ind_pct, ind_rd_intensity_pct, log_gdp_pc) %>% scale()
X_demo <- master_v2 %>% select(urban_pct, jr_nonurban_pct, log_pop) %>% scale()
X_fisc <- master_v2 %>% select(fiscal_self_suff_pct, fiscal_edu_share_pct, fiscal_edu_pc_yuan, edu_tuition_share_pct) %>% scale()

vp <- varpart(Y_vet, X_ind, X_demo, X_fisc)
vp_marg <- tibble(
  pillar = c("Industry & Tech (X1)", "Demographic & Urban-Rural (X2)", "Fiscal & Governance (X3)", "Full Combined Model"),
  adj_R2 = c(vp$part$fract$Adj.R.squared[1:3], vp$part$fract$Adj.R.squared[7]),
  p_marginal = c(
    anova.cca(rda(Y_vet, X_ind),  permutations = 9999)$`Pr(>F)`[1],
    anova.cca(rda(Y_vet, X_demo), permutations = 9999)$`Pr(>F)`[1],
    anova.cca(rda(Y_vet, X_fisc), permutations = 9999)$`Pr(>F)`[1],
    anova.cca(rda(Y_vet ~ ., data = as.data.frame(cbind(X_ind, X_demo, X_fisc))), permutations = 9999)$`Pr(>F)`[1]
  )
)
write_csv(vp_marg, file.path(DIR_RES, "varpart_marginal_v2.csv"))

# 面板混合效应模型 (2021-2024, n=124)
panel_mod <- panel_31 %>%
  left_join(master_v2 %>% select(prov, sec_ind_pct, ind_rd_intensity_pct, fiscal_self_suff_pct), by = "prov") %>%
  mutate(
    year_c = year - 2021,
    z_urban = as.numeric(scale(urban_pct)), z_inc = as.numeric(scale(log(disp_inc))),
    z_pop = as.numeric(scale(log(pop_10k))), z_rd = as.numeric(scale(ind_rd_intensity_pct)),
    z_sec = as.numeric(scale(sec_ind_pct)), z_fisc = as.numeric(scale(fiscal_self_suff_pct)),
    region = factor(region, levels = c("East", "Central", "West", "Northeast"))
  )

m_sve_final <- lmer(sve_share_adm ~ year_c * region + z_urban + z_inc + z_pop + z_rd + z_fisc + (1 | prov), data = panel_mod, REML = TRUE)
m_hve_final <- lmer(hve_share_adm ~ year_c * region + z_urban + z_inc + z_pop + z_rd + z_fisc + (1 | prov), data = panel_mod, REML = TRUE)

# 2024 扩展截面模型: 包含核心5大机制 + 新增“高校高级职称密度(教学师资)”与“制造业私营月薪(薪酬引力)”!
cs_mod <- master_v2 %>%
  mutate(
    z_nonurb = as.numeric(scale(jr_nonurban_pct)),
    z_sec    = as.numeric(scale(sec_ind_pct)),
    z_rd     = as.numeric(scale(ind_rd_intensity_pct)),
    z_edushr = as.numeric(scale(fiscal_edu_share_pct)),
    z_pop    = as.numeric(scale(log_pop)),
    z_fisc   = as.numeric(scale(fiscal_self_suff_pct)),
    log_str_sve = log(str_sve_2024)
  )

f_orth <- ~ z_nonurb + z_sec + z_rd + z_edushr + z_pop
cs_models <- list(
  HVE_Share_2024     = lm(update(f_orth, hve_share_adm ~ .), data = cs_mod),
  SVE_Suppression    = lm(sve_share_adm ~ z_nonurb + z_fisc + z_sec + z_rd + z_pop, data = cs_mod),
  Tuition_Share_23   = lm(update(f_orth, edu_tuition_share_pct ~ .), data = cs_mod),
  HE_AdvTitle_2024   = lm(update(f_orth, he_adv_title_pct ~ .), data = cs_mod),
  Wage_PrivMfg_2024  = lm(update(f_orth, wage_priv_mfg_mo ~ .), data = cs_mod),
  Log_SVE_STR_2024   = lm(update(f_orth, log_str_sve ~ .), data = cs_mod)
)

cs_diag <- bind_rows(lapply(names(cs_models), function(nm) {
  m <- cs_models[[nm]]; sm <- summary(m)
  rmc <- moran.mc(residuals(m), lw_q, nsim = 9999)
  tibble(model = nm, R2 = sm$r.squared, adj_R2 = sm$adj.r.squared,
         F_stat = unname(sm$fstatistic[1]),
         model_p = pf(sm$fstatistic[1], sm$fstatistic[2], sm$fstatistic[3], lower.tail = FALSE),
         AIC = AIC(m), max_VIF = max(car::vif(m)),
         resid_moran_I = as.numeric(rmc$statistic), resid_moran_p = rmc$p.value,
         shapiro_p = shapiro.test(residuals(m))$p.value)
}))
write_csv(cs_diag, file.path(DIR_RES, "cross_section_diagnostics_v2.csv"))
print(cs_diag)

# 1,000次 Bootstrap + 31省 LOSO 审计
B <- 1000
cs_coef_boot <- bind_rows(lapply(names(cs_models), function(nm) {
  m <- cs_models[[nm]]
  base_t <- tidy(m, conf.int = TRUE) %>% mutate(model = nm, .before = 1)
  bm <- replicate(B, coef(lm(formula(m), data = cs_mod[sample.int(nrow(cs_mod), replace = TRUE), ])))
  bci <- apply(bm, 1, quantile, probs = c(0.025, 0.975), na.rm = TRUE)
  base_t %>% mutate(boot_ci_low = bci[1, term], boot_ci_high = bci[2, term], boot_sig = (boot_ci_low * boot_ci_high) > 0)
}))
write_csv(cs_coef_boot, file.path(DIR_RES, "cross_section_coefficients_boot_v2.csv"))
cat("\nKey New Models (Teaching Quality & Manufacturing Wage Pull):\n")
print(cs_coef_boot %>% filter(model %in% c("HE_AdvTitle_2024", "Wage_PrivMfg_2024"), term != "(Intercept)") %>%
        select(model, term, estimate, p.value, boot_ci_low, boot_ci_high, boot_sig))

loso_tbl <- bind_rows(lapply(names(cs_models), function(nm) {
  m0 <- cs_models[[nm]]; f0 <- formula(m0); c0 <- coef(m0)
  bind_rows(lapply(seq_len(nrow(cs_mod)), function(i) {
    mi <- lm(f0, data = cs_mod[-i, ])
    tibble(model = nm, dropped_prov = cs_mod$prov[i], term = names(coef(mi)),
           est_loso = as.numeric(coef(mi)), orig_est = as.numeric(c0[names(coef(mi))]))
  }))
})) %>%
  group_by(model, term) %>%
  summarise(orig_est = first(orig_est), loso_min = min(est_loso), loso_max = max(est_loso),
            same_sign_rate = mean(sign(est_loso) == sign(orig_est)) * 100,
            most_influential_prov = dropped_prov[which.max(abs(est_loso - orig_est))], .groups = "drop")
write_csv(loso_tbl, file.path(DIR_RES, "loso_sensitivity_v2.csv"))

# ------------------------------------------------------------------------------
# MODULE 5: 2010–2024 15年私营行业薪酬 CAGR 与技能溢价分析
# ------------------------------------------------------------------------------
ind_cagr <- ind_wages %>%
  pivot_longer(-year, names_to = "industry", values_to = "wage_rmb") %>%
  group_by(industry) %>%
  summarise(
    wage_2010 = wage_rmb[year == 2010],
    wage_2019 = wage_rmb[year == 2019],
    wage_2024 = wage_rmb[year == 2024],
    monthly_2024 = wage_2024 / 12,
    cagr_10_24_pct = ((wage_2024 / wage_2010)^(1/14) - 1) * 100,
    cagr_19_24_pct = ((wage_2024 / wage_2019)^(1/5) - 1) * 100,
    ratio_to_all_2024 = wage_2024 / ind_wages$all_private[ind_wages$year == 2024],
    .groups = "drop"
  ) %>%
  arrange(desc(wage_2024))
write_csv(ind_cagr, file.path(DIR_RES, "industry_wage_cagr_2010_2024.csv"))
cat("\n15-Year Private Sector Wage Growth (CSY-2025 Table 4-13):\n")
print(ind_cagr)

# ------------------------------------------------------------------------------
# MODULE 6: 河南省专属14维全国排名、百分位与标杆对标全景诊断
# Henan Deep-Dive 14-Dimension National Rank, Z-score & Benchmark Profile
# ------------------------------------------------------------------------------
cat("\n=== MODULE 6: Henan 14-Dimension Benchmark Profile ===\n")

bench_metrics <- tibble(
  var = c("hve_enr", "jr_enr_total", "sve_enr", "hve_share_adm", "edu_tuition_share_pct",
          "jr_nonurban_pct", "str_sve_2024", "sve_share_adm", "voc_bach_share",
          "pri_chg_21_24_pct", "fiscal_self_suff_pct", "gdp_pc_yuan", "he_senior_pct", "wage_priv_mfg_mo"),
  label_cn = c("高职专科在校生(万人)", "初中在校生源池(万人)", "中职在校生(万人)", "高职承载率(%)", "家庭学费占教育经费(%)",
               "镇乡初中生源占比(%)", "中职生师比", "中职分流率(%)", "职业本科占高职招生(%)",
               "21→24小学在校生增速(%)", "地方财政自给率(%)", "人均GDP(元)", "高校正高职称占比(%)", "制造业私营月均工资(元)"),
  label_en = c("HVE Enrolment (10k)", "Junior HS Cohort (10k)", "SVE Enrolment (10k)", "HVE Share of HE (%)", "Tuition Share of Edu (%)",
               "Non-urban Junior HS (%)", "SVE Student-Teacher Ratio", "SVE Share of HS (%)", "Voc. Bach. Share (%)",
               "Primary Cohort Shift 21-24 (%)", "Fiscal Self-Sufficiency (%)", "GDP per Capita (RMB)", "HE Full-Prof Share (%)", "Private Mfg Wage (RMB/mo)"),
  scale_div = c(1e4, 1e4, 1e4, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1),
  higher_is_better = c(NA, NA, NA, NA, FALSE, NA, FALSE, NA, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE)
)

hn_profile <- bind_rows(lapply(seq_len(nrow(bench_metrics)), function(i) {
  v <- bench_metrics$var[i]; dv <- bench_metrics$scale_div[i]
  vec <- master_v2[[v]] / dv
  val_hn  <- vec[master_v2$prov == "河南"]
  val_nat <- mean(vec)
  val_cen <- mean(vec[master_v2$region == "Central"])
  val_ejg <- mean(vec[master_v2$prov %in% c("江苏","广东","山东")])
  rk_desc <- rank(-vec, ties.method = "min")[master_v2$prov == "河南"]
  pctile  <- mean(vec <= val_hn) * 100
  z_hn    <- (val_hn - mean(vec)) / sd(vec)
  tibble(
    var = v, label_cn = bench_metrics$label_cn[i], label_en = bench_metrics$label_en[i],
    henan = round(val_hn, 2), national_mean = round(val_nat, 2),
    central_mean = round(val_cen, 2), east_top3_mean = round(val_ejg, 2),
    rank_desc_of_31 = as.integer(rk_desc), percentile_pct = round(pctile, 1),
    z_score = round(z_hn, 2)
  )
}))
write_csv(hn_profile, file.path(DIR_RES, "henan_benchmark_profile.csv"))
print(hn_profile, n = 20)

# 出版级 sjPlot::tab_model HTML 参数表
tab_v2_cs <- sjPlot::tab_model(
  cs_models$HVE_Share_2024, cs_models$SVE_Suppression, cs_models$Tuition_Share_23,
  cs_models$HE_AdvTitle_2024, cs_models$Wage_PrivMfg_2024,
  dv.labels = c("HVE Share (%)", "SVE Suppression (%)", "Tuition Share (%)",
                "HE Adv. Title Share (%)", "Private Mfg Wage (RMB/mo)"),
  show.aic = TRUE, digits = 3
)
writeLines(tab_v2_cs$page.complete, file.path(DIR_RES, "tab_model_v2_extended.html"))

tab_v2_panel <- sjPlot::tab_model(
  m_sve_final, m_hve_final,
  dv.labels = c("Secondary Vocational Share (%, 2021–2024)", "Higher Vocational Share (%, 2021–2024)"),
  show.re.var = TRUE, show.icc = TRUE, show.aic = TRUE, digits = 3
)
writeLines(tab_v2_panel$page.complete, file.path(DIR_RES, "tab_model_v2_panel.html"))

saveRDS(
  list(
    nat_ts = nat_ts, nat_gam_pred = nat_gam_pred, cohort_fc = cohort_fc,
    master_v2 = master_v2, arch_df = arch_df, prov_sf = prov_sf,
    moran_tbl = moran_tbl, lisa_all = lisa_all, theil_all = theil_all,
    pca_fit = pca_fit, pca_var_exp = pca_var_exp, vp = vp, vp_marg = vp_marg,
    m_sve_final = m_sve_final, m_hve_final = m_hve_final,
    cs_diag = cs_diag, cs_coef_boot = cs_coef_boot, loso_tbl = loso_tbl,
    ind_wages = ind_wages, ind_cagr = ind_cagr,
    henan_ts = henan_ts, henan_zsb = henan_zsb, henan_fnd = henan_fnd, hn_profile = hn_profile,
    w1_ent = w1_ent, w2_ent = w2_ent
  ),
  file.path(DIR_RES, "models_workspace_v2.rds")
)

cat("\n=== V2 EXTENDED MODELS & HENAN DIAGNOSTICS COMPLETED SUCCESSFULLY ===\n")
