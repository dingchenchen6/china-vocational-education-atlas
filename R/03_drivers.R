# ============================================================
# Scientific question / 科学问题:
#   什么因素驱动省际职业教育的"结构"（职普比）、"规模"（高职密度）与"条件"（生均设备）？
#   省际"横截面"差异与省内"时间"变化的驱动是否一致？是否存在非线性（倒U）关系？
#   Drivers of TVET structure, scale and resources: between- vs within-province effects, nonlinearity.
# Input / 输入: data/panel_province_2017_2024.csv (31 省 × 8 年 = 248)
# Workflow / 流程: 1 变量构造与标准化 2 年份固定效应混合OLS(组间) 3 双向固定效应(组内)
#                  4 GAM 非线性 + 省份随机效应 5 随机森林 + 留一省交叉验证 + 置换重要性
# Key assumptions / 关键假设: 观察性相关而非因果；聚类到省份的稳健标准误
# Packages / 主要包: fixest, mgcv, ranger
# Output / 输出: results/drivers_*.csv; Fig4_drivers
# ============================================================
source("R/00_setup.R")
suppressPackageStartupMessages({ library(fixest); library(mgcv); library(ranger) })
select <- dplyr::select
P <- read_csv("data/panel_province_2017_2024.csv", show_col_types = FALSE) |>
  mutate(y_vg = qlogis(vg_ratio_enroll), y_hv = log(hv_per_10k), y_eq = log(sv_equip_per_stu),
         lgdp = log(gdp_pc), cohort = junior_grad / (pop_10k * 10),   # 每千人初中毕业生（队列压力）
         ind2 = ind2_share, urban = urban_rate)
X <- c(lgdp = "人均GDP（对数）", ind2 = "第二产业占比", urban = "城镇化率", cohort = "队列压力（初中毕业生/千人）")
Y <- c(y_vg = "中职招生比例（logit）", y_hv = "万人高职在校生（对数）", y_eq = "中职生均设备值（对数）")
Z <- P |> mutate(across(all_of(names(X)), ~ (.x - mean(.x)) / sd(.x), .names = "{.col}_z"))
write_csv(P |> select(region, year, all_of(names(X)), all_of(names(Y))) |>
            summarise(across(-c(region, year), list(mean = mean, sd = sd))) |> pivot_longer(everything()),
          "results/drivers_descriptives.csv")

# ---- 2–3. 组间（年份FE）与组内（双向FE）/ between & within ----
fit_all <- list()
for (y in names(Y)) {
  rhs <- paste0(names(X), "_z", collapse = " + ")
  m_pool <- feols(as.formula(paste(y, "~", rhs, "| year")), data = Z, cluster = ~region)
  m_twfe <- feols(as.formula(paste(y, "~", rhs, "| region + year")), data = Z, cluster = ~region)
  fit_all[[y]] <- list(pool = m_pool, twfe = m_twfe)
}
coef_tab <- purrr::imap_dfr(fit_all, function(ms, y) purrr::imap_dfr(ms, function(m, spec) {
  ct <- coeftable(m); ci <- confint(m); sp <- spec
  w2 <- if (sp == "twfe") unname(r2(m, "wr2")) else NA_real_
  tibble(outcome = y, spec = sp, term = sub("_z$", "", rownames(ct)), est = ct[, 1], se = ct[, 2],
         p = ct[, 4], lo = ci[, 1], hi = ci[, 2], r2 = unname(r2(m, "r2")), wr2 = w2)
}))
write_csv(coef_tab, "results/drivers_fe_coefficients.csv")
etable(unlist(fit_all, recursive = FALSE), file = "results/drivers_fe_table.txt", replace = TRUE)

# 倒U检验：职普比与收入的二次项 / inverted-U test (pooled with year FE)
m_q <- feols(y_vg ~ lgdp + I(lgdp^2) + ind2 + urban + cohort | year, data = P, cluster = ~region)
b <- coef(m_q); turn <- exp(-b["lgdp"] / (2 * b[grep("lgdp\\^2", names(b))]))
sink("results/drivers_inverted_u.txt"); print(summary(m_q)); cat("\nTurning point (元/人):", round(turn), "\n"); sink()

# ---- 4. GAM（省份随机效应）/ GAM with province random effect ----
P$region_f <- factor(P$region); P$year_f <- factor(P$year)
gam_vg <- gam(y_vg ~ s(lgdp, k = 5) + s(ind2, k = 5) + s(urban, k = 5) + s(cohort, k = 5) + year_f +
                s(region_f, bs = "re"), data = P, method = "REML")
sink("results/drivers_gam_vg.txt"); print(summary(gam_vg)); sink()
pd_gam <- function(v) {
  nd <- P |> summarise(across(c(lgdp, ind2, urban, cohort), median)) |>
    slice(rep(1, 100)) |> mutate(year_f = factor(2024, levels = levels(P$year_f)), region_f = P$region_f[1])
  nd[[v]] <- seq(min(P[[v]]), max(P[[v]]), length.out = 100)
  pr <- predict(gam_vg, nd, se.fit = TRUE, exclude = "s(region_f)")
  f <- as.numeric(pr$fit); se <- as.numeric(pr$se.fit)
  tibble(var = v, x = nd[[v]], fit = plogis(f), lo = plogis(f - 1.96 * se), hi = plogis(f + 1.96 * se))
}
gam_pd <- purrr::map_dfr(names(X), pd_gam); write_csv(gam_pd, "results/drivers_gam_partial.csv")

# ---- 5. 随机森林 + 留一省交叉验证 / RF with leave-one-province-out CV ----
rf_eval <- function(y) {
  dat <- P |> select(region, all_of(y), all_of(names(X)), year)
  pred <- numeric(nrow(dat))
  for (r in unique(dat$region)) {
    tr <- dat$region != r
    m <- ranger(as.formula(paste(y, "~", paste(c(names(X), "year"), collapse = "+"))), data = dat[tr, ],
                num.trees = 500, seed = 1)
    pred[!tr] <- predict(m, dat[!tr, ])$predictions
  }
  r2_cv <- 1 - sum((dat[[y]] - pred)^2) / sum((dat[[y]] - mean(dat[[y]]))^2)
  mfull <- ranger(as.formula(paste(y, "~", paste(c(names(X), "year"), collapse = "+"))), data = dat,
                  num.trees = 1000, importance = "permutation", seed = 1)
  imp <- mfull$variable.importance
  tibble(outcome = y, var = names(imp), imp = imp / sum(pmax(imp, 0)), r2_lopo = r2_cv, r2_oob = mfull$r.squared)
}
rf <- purrr::map_dfr(names(Y), rf_eval); write_csv(rf, "results/drivers_rf_importance.csv")

# ================= 图 4 / Figure 4 =================
cf <- coef_tab |> mutate(term_lab = factor(X[term], levels = rev(X)), out_lab = factor(Y[outcome], levels = Y),
                         spec_lab = ifelse(spec == "pool", "组间（年份FE）", "组内（省份+年份FE）"),
                         sig = p < 0.05)
f4a <- ggplot(cf, aes(est, term_lab, colour = spec_lab, shape = sig)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey50") +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, linewidth = 0.45, position = position_dodge(width = 0.55)) +
  geom_point(size = 1.8, position = position_dodge(width = 0.55), fill = "white") +
  facet_wrap(~ out_lab, nrow = 1, scales = "free_x") +
  scale_colour_manual(values = c("组间（年份FE）" = PAL[["sv"]], "组内（省份+年份FE）" = PAL[["hv"]]), name = NULL) +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 21), labels = c(`TRUE` = "p<0.05", `FALSE` = "n.s."), name = NULL) +
  labs(x = "标准化系数（1 SD 变化的效应，95% CI；省级聚类稳健标准误）", y = NULL,
       title = "驱动因素：省际差异与省内变化的机制并不相同", tag = "a") +
  theme_pub() + theme(legend.position = "top", legend.justification = "left", panel.grid.major.x = element_line(linewidth = 0.2, colour = "grey92"))

# 方差分解：年份 / 省份制度（FE）/ 经济—人口协变量 / 共享 / 残差
# Variance partitioning (cf. varpart): year, province FE, covariates, shared, residual
vp <- purrr::map_dfr(names(Y), function(y) {
  r2f <- function(f) summary(lm(as.formula(f), data = P))$r.squared
  xs <- paste(names(X), collapse = " + ")
  R_y <- r2f(paste(y, "~ factor(year)")); R_x <- r2f(paste(y, "~ factor(year) +", xs))
  R_p <- r2f(paste(y, "~ factor(year) + region")); R_f <- r2f(paste(y, "~ factor(year) + region +", xs))
  tibble(outcome = y, `年份` = R_y, `经济—人口协变量（独有）` = R_f - R_p, `省份固定效应（独有）` = R_f - R_x,
         `共享部分` = R_x + R_p - R_y - R_f, `残差` = 1 - R_f)
})
write_csv(vp, "results/drivers_variance_partition.csv")
vp_long <- vp |> pivot_longer(-outcome) |>
  mutate(name = factor(name, levels = rev(c("省份固定效应（独有）", "共享部分", "经济—人口协变量（独有）", "年份", "残差"))),
         out_lab = factor(Y[outcome], levels = rev(Y)))
f4b <- ggplot(vp_long, aes(value, out_lab, fill = name)) +
  geom_col(width = 0.6, colour = "white", linewidth = 0.3) +
  geom_text(aes(label = ifelse(value > 0.06, percent(value, 1), "")), position = position_stack(vjust = 0.5),
            size = 2.1, family = FONT, colour = ifelse(vp_long$name %in% c("残差", "共享部分"), "grey15", "white")) +
  scale_fill_manual(values = c("省份固定效应（独有）" = PAL[["vu"]], "共享部分" = "#E39A8F", "经济—人口协变量（独有）" = PAL[["sv"]],
                               "年份" = PAL[["gh"]], "残差" = "grey88"), name = NULL, breaks = rev(levels(vp_long$name))) +
  scale_x_continuous(labels = percent_format(1), expand = c(0, 0)) +
  labs(x = "方差解释比例（R² 分解）", y = NULL, title = "结构由\u201c省份制度\u201d锚定，条件随经济基本面变化", tag = "b") +
  theme_pub() + theme(legend.position = "top", legend.justification = "left", panel.grid.major.y = element_blank())

rf_p <- rf |> mutate(var_lab = factor(c(X, year = "年份")[var], levels = rev(c(X, year = "年份"))),
                     out_lab = factor(Y[outcome], levels = Y))
r2lab <- rf_p |> distinct(out_lab, r2_lopo, r2_oob)
f4c <- ggplot(rf_p, aes(imp, var_lab)) +
  geom_col(fill = PAL[["tech"]], width = 0.65) +
  geom_text(data = r2lab, aes(x = Inf, y = 0.7, label = sprintf("LOPO-CV R² = %.2f\nOOB R² = %.2f", r2_lopo, r2_oob)),
            hjust = 1.05, vjust = 0, size = 2.1, family = FONT, inherit.aes = FALSE, lineheight = 0.9) +
  facet_wrap(~ out_lab, nrow = 1) + scale_x_continuous(labels = percent_format(1)) +
  labs(x = "置换重要性（归一化）", y = NULL, title = "随机森林：变量重要性与留一省外推能力", tag = "c") + theme_pub()
fig4 <- f4a / f4b / f4c + plot_layout(heights = c(1.1, 1, 0.9))
save_fig(with_src(fig4, "prov"), "Fig4_drivers", 183, 200)
print(coef_tab |> mutate(across(where(is.numeric), ~ round(.x, 3))), n = 30)
print(rf |> distinct(outcome, r2_lopo, r2_oob)); cat("turning point:", turn, "\n"); print(summary(gam_vg)$s.table)
