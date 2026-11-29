# ============================================================
# Scientific question / 科学问题:
#   已出生队列决定了 2026–2043 年进入高中阶段（15 岁）与高职（18 岁）的人口上限。
#   在不同"职普分流"政策情景下，职业教育的招生规模将如何演变？何时达峰、何时断崖？
#   Cohort-based projection of TVET intake to 2040 under policy scenarios.
# Input / 输入: 年鉴出生率与年末人口（1996–2024）；2025 年出生 792 万（统计公报）；全国序列
# Workflow / 流程: 1 出生数重建 2 标定"初中毕业生/15年前出生" 3 情景推演 4 图6
# Key assumptions / 关键假设:
#   (1) 出生数 = 出生率 × 年均人口（年鉴七普修订口径）；(2) 初中毕业生 = k × 15 年前出生，
#   k 取 2021–2025 均值（区间取历史最小/最大）；(3) 高中阶段升学率保持 2025 年水平；
#   (4) 高职招生 = m × 18 年前出生，m 两种情景（保持 2025 / 年增 1.5% 至 2035）。
#   推演为"情景"而非预测；未考虑跨国迁移与死亡（15 岁前死亡率极低）。
# Output / 输出: results/projection_*.csv; Fig6_demographic_projection
# ============================================================
source("R/00_setup.R")
N <- read_csv("results/national_series_harmonised.csv", show_col_types = FALSE)
BR <- read_csv("data/raw_manual/nbs_birthrate_pop_1996_2024.csv", show_col_types = FALSE) |>
  arrange(year) |> mutate(births = birth_rate_permille / 1000 * (pop_end_10k + lag(pop_end_10k)) / 2) |>
  filter(!is.na(births)) |> select(year, births) |>
  bind_rows(tibble(year = 2025, births = 792))            # 2025 年统计公报
stopifnot(abs(BR$births[BR$year == 2024] - 954) < 3)    # 与公报 954 万核对 / check vs bulletin

# ---- 2. 标定 / calibration ----
cal <- N |> filter(year >= 2012) |> select(year, junior_grad, gh_enroll, sv_enroll_incl, hv_enroll) |>
  left_join(BR |> transmute(year = year + 15, b15 = births), by = "year") |>
  left_join(BR |> transmute(year = year + 18, b18 = births), by = "year") |>
  mutate(k = junior_grad / b15, cont = (gh_enroll + sv_enroll_incl) / junior_grad, m = hv_enroll / b18)
write_csv(cal, "results/projection_calibration.csv")
k_mid <- mean(cal$k[cal$year >= 2021]); k_rng <- range(cal$k[cal$year >= 2016])
cont25 <- cal$cont[cal$year == 2025]; m25 <- cal$m[cal$year == 2025]
s25 <- N$share_sv_incl[N$year == 2025]

# ---- 3. 情景推演 / scenarios ----
yrs <- 2026:2043
proj <- tibble(year = yrs) |>   # 15 岁队列只能推至 2040（出生数据止于 2025）
  left_join(BR |> transmute(year = year + 15, b15 = births), by = "year") |>
  left_join(BR |> transmute(year = year + 18, b18 = births), by = "year") |>
  mutate(junior = k_mid * b15, junior_lo = k_rng[1] * b15, junior_hi = k_rng[2] * b15,
         upper_entr = junior * cont25)
sc <- tibble(scn = c("S1 延续近期下行", "S2 维持 2025 比例", "S3 回升至 40%"),
             path = list(function(t) pmax(0.22, s25 - 0.025 * (t - 2025)),
                         function(t) rep(s25, length(t)),
                         function(t) pmin(0.40, s25 + 0.014 * (t - 2025))))
proj_sv <- purrr::map2_dfr(sc$scn, sc$path, function(n, f) proj |>
  mutate(scn = n, share = f(year), sv = upper_entr * share, sv_lo = junior_lo * cont25 * share,
         sv_hi = junior_hi * cont25 * share))
proj_hv <- bind_rows(
  proj |> mutate(scn = "H1 参与率维持 2025", hv = b18 * m25),
  proj |> mutate(scn = "H2 参与率年增 1.5%（至 2035）", hv = b18 * m25 * 1.015^(pmin(year, 2035) - 2025)))
write_csv(proj_sv, "results/projection_secondary_voc.csv"); write_csv(proj_hv, "results/projection_higher_voc.csv")
proj_sv <- proj_sv |> filter(!is.na(sv))
peak15 <- proj$year[which.max(proj$b15)]; peak18 <- proj$year[which.max(proj$b18)]
summ <- tibble(
  k_mid = k_mid, cont25 = cont25, m25 = m25, s25 = s25, peak_year_age15 = peak15, peak_year_age18 = peak18,
  upper_entr_2025 = 1074.93 + 526.5,
  upper_entr_peak = max(proj$upper_entr, na.rm = TRUE), upper_entr_2040 = proj$upper_entr[proj$year == 2040],
  drop_peak_to_2040 = 1 - proj$upper_entr[proj$year == 2040] / max(proj$upper_entr, na.rm = TRUE),
  sv_S2_peak = max(proj_sv$sv[proj_sv$scn == "S2 维持 2025 比例"], na.rm = TRUE),
  sv_S2_2040 = proj_sv$sv[proj_sv$scn == "S2 维持 2025 比例" & proj_sv$year == 2040],
  sv_S1_2040 = proj_sv$sv[proj_sv$scn == "S1 延续近期下行" & proj_sv$year == 2040],
  sv_S3_2040 = proj_sv$sv[proj_sv$scn == "S3 回升至 40%" & proj_sv$year == 2040],
  hv_2025 = 551.70, hv_H1_peak = max(proj_hv$hv[proj_hv$scn == "H1 参与率维持 2025"]),
  hv_H1_2043 = proj_hv$hv[proj_hv$scn == "H1 参与率维持 2025" & proj_hv$year == 2043])
write_csv(summ, "results/projection_summary.csv"); print(summ, width = Inf)

# ================= 图 6 / Figure 6 =================
cohort <- bind_rows(
  N |> filter(year >= 2012) |> transmute(year, value = junior_grad, type = "观测：初中毕业生"),
  proj |> filter(!is.na(junior)) |> transmute(year, value = junior, type = "推演：初中毕业生（k×15年前出生）"))
f6a <- ggplot() +
  annotate("rect", xmin = 2025.5, xmax = 2043.5, ymin = -Inf, ymax = Inf, fill = "grey96") +
  geom_ribbon(data = proj |> filter(!is.na(junior)), aes(year, ymin = junior_lo, ymax = junior_hi), fill = PAL[["gh"]], alpha = 0.25) +
  geom_line(data = cohort, aes(year, value, linetype = type), colour = "grey20", linewidth = 0.6) +
  annotate("text", x = peak15 + 0.5, y = max(proj$junior_hi, na.rm = TRUE) + 40, label = sprintf("%d 年达峰", peak15), hjust = 0, size = 2.3, family = FONT) +
  annotate("text", x = 2040, y = proj$junior[proj$year == 2040] - 150, label = "2040 年较峰值\n下降约 60%", size = 2.1, family = FONT, hjust = 1) +
  scale_linetype_manual(values = c("solid", "22"), name = NULL) +
  scale_x_continuous(breaks = seq(2012, 2043, 4)) +
  scale_y_continuous(limits = c(0, 2350)) +
  labs(x = NULL, y = "初中毕业生（万人）", title = "15 岁队列：先“挤”后“空”", tag = "a") +
  theme_pub() + theme(legend.position = c(0.33, 0.12))

obs_sv <- N |> filter(year >= 2012) |> transmute(year, sv = sv_enroll_incl)
sc_col <- c("S1 延续近期下行" = PAL[["vu"]], "S2 维持 2025 比例" = PAL[["sv"]], "S3 回升至 40%" = PAL[["tech"]])
f6b <- ggplot() +
  annotate("rect", xmin = 2025.5, xmax = 2043.5, ymin = -Inf, ymax = Inf, fill = "grey96") +
  geom_ribbon(data = proj_sv, aes(year, ymin = sv_lo, ymax = sv_hi, fill = scn), alpha = 0.15) +
  geom_line(data = proj_sv, aes(year, sv, colour = scn), linewidth = 0.7) +
  geom_line(data = obs_sv, aes(year, sv), colour = "grey15", linewidth = 0.7) + geom_point(data = obs_sv, aes(year, sv), size = 0.9) +
  scale_colour_manual(values = sc_col, name = NULL) + scale_fill_manual(values = sc_col, guide = "none") +
  scale_x_continuous(breaks = seq(2012, 2043, 4)) + scale_y_continuous(limits = c(0, NA)) +
  labs(x = NULL, y = "中职（含技工）招生（万人）", title = "中职招生情景", subtitle = "阴影为 k 的历史区间", tag = "b") +
  theme_pub() + theme(legend.position = c(0.3, 0.2))

obs_hv <- N |> filter(year >= 2017) |> transmute(year, hv = hv_enroll)
f6c <- ggplot() +
  annotate("rect", xmin = 2025.5, xmax = 2043.5, ymin = -Inf, ymax = Inf, fill = "grey96") +
  geom_line(data = proj_hv, aes(year, hv, colour = scn), linewidth = 0.7) +
  geom_line(data = obs_hv, aes(year, hv), colour = "grey15", linewidth = 0.7) + geom_point(data = obs_hv, aes(year, hv), size = 0.9) +
  scale_colour_manual(values = c(PAL[["hv"]], PAL[["extra"]]), name = NULL) +
  scale_x_continuous(breaks = seq(2017, 2043, 4)) + scale_y_continuous(limits = c(0, NA)) +
  labs(x = NULL, y = "高职（专科）招生（万人）", title = "高职招生情景（18 岁队列）", tag = "c") +
  theme_pub() + theme(legend.position = c(0.35, 0.2))

idx <- proj |> filter(year %in% c(2028, 2031, 2034, 2037, 2040, 2043)) |>  # 2043 年 15 岁队列缺失
  transmute(year, `15 岁队列` = b15 / BR$births[BR$year == 2010], `18 岁队列` = b18 / BR$births[BR$year == 2007]) |>
  pivot_longer(-year) |> filter(!is.na(value))
f6d <- ggplot(idx, aes(factor(year), value, fill = name)) +
  geom_hline(yintercept = 1, linewidth = 0.3, linetype = "22") +
  geom_col(position = position_dodge(0.75), width = 0.7) +
  geom_text(aes(label = sprintf("%.2f", value)), position = position_dodge(0.75), vjust = -0.4, size = 2, family = FONT) +
  scale_fill_manual(values = c(`15 岁队列` = PAL[["sv"]], `18 岁队列` = PAL[["hv"]]), name = NULL) +
  scale_y_continuous(limits = c(0, 1.35), expand = c(0, 0)) +
  labs(x = NULL, y = "相对 2025 年入学队列", title = "学龄人口指数（2025 = 1）", tag = "d") +
  theme_pub() + theme(legend.position = "top", legend.justification = "left")
fig6 <- (f6a | f6b) / (f6c | f6d)
save_fig(with_src(fig6, "moe"), "Fig6_demographic_projection", 183, 150)
print(cal |> select(year, k, cont, m) |> mutate(across(-year, ~ round(.x, 3))), n = 20)
