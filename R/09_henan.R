# ============================================================
# Scientific question / 科学问题:
#   河南作为人口第一大省与职业教育大省，其职教结构、条件与出路在全国处于什么位置？
#   2017–2025 年变化由人口还是分流驱动？2040 年前学龄人口的“断崖”将如何冲击河南职教？
#   Henan deep-dive: position, decomposition, and cohort projection.
# Input / 输入: data/raw_manual/henan_bulletin_series.csv（河南省教育事业发展统计公报、河南统计公报）；
#               data/panel_province_2017_2024.csv；results/national_series_harmonised.csv；results/projection_*.csv
# Workflow / 流程: 1 河南与全国对比 2 31 省百分位位次 3 河南 LMDI 分解 4 河南学龄人口推演 5 图10
# Key assumptions / 关键假设:
#   (1) 河南公报中职含技工学校，且技工数据滞后一年（公报惯例），与全国“含技工”序列近似可比；
#   (2) 推演：2026–28 年初中毕业生 = 3 年前初中招生；2029–34 年 = 9 年前小学招生 × 0.976（小学→初中比）；
#       2035–40 年 = 15 年前出生 × 0.948（出生→小学比）× 0.976；2020 年出生 91.7 万为人口发展报告推算值。
# Output / 输出: results/henan_*.csv; Fig10_henan
# ============================================================
source("R/00_setup.R")
select <- dplyr::select
H <- read_csv("data/raw_manual/henan_bulletin_series.csv", show_col_types = FALSE)
P <- read_csv("data/panel_province_2017_2024.csv", show_col_types = FALSE)
N <- read_csv("results/national_series_harmonised.csv", show_col_types = FALSE)
PJ <- read_csv("results/projection_secondary_voc.csv", show_col_types = FALSE)

# ---- 1. 河南与全国对比 / Henan vs national ----
cmp <- H |> select(year, h_share = sv_share_enroll_pct, h_trans = sv_enroll_incl, junior_grad, gh_enroll, hv_enroll_zk, ug_enroll, ger_higher) |>
  mutate(h_share = h_share / 100, h_trans = h_trans / junior_grad) |>
  left_join(N |> select(year, n_share = share_sv_incl, n_trans = transition_incl), by = "year")
write_csv(cmp, "results/henan_vs_national.csv")

# ---- 2. 31 省百分位位次 / percentile ranks ----
IND <- c(vg_ratio_enroll = "中职招生比例", sv_transition = "中职分流率", hv_per_10k = "高职密度",
         sv_equip_per_stu = "生均设备值", sv_stu_teacher = "生师比（越高越差）", ext_teacher_ratio = "校外/行业教师比",
         cert_rate = "毕业生获证率", retention_g12 = "一→二年级巩固率", postgrad_share = "教师研究生比例", gdp_pc = "人均 GDP")
rk <- P |> filter(year %in% c(2018, 2024)) |> group_by(year) |>
  mutate(across(all_of(names(IND)), ~ percent_rank(.x))) |> ungroup() |> filter(region == "河南") |>
  select(year, all_of(names(IND))) |> pivot_longer(-year, names_to = "var", values_to = "pr") |>
  mutate(lab = factor(IND[var], levels = rev(IND)))
raw <- P |> filter(region == "河南", year %in% c(2018, 2024)) |> select(year, all_of(names(IND))) |>
  pivot_longer(-year, names_to = "var", values_to = "val")
rk <- rk |> left_join(raw, by = c("year", "var"))
write_csv(rk, "results/henan_percentile_ranks.csv")

# ---- 3. 河南 LMDI：中职（含技工）招生 = 初中毕业生 × 分流率 ----
Lm <- function(a, b) ifelse(abs(a - b) < 1e-9, a, (a - b) / (log(a) - log(b)))
hl <- H |> transmute(year, E = sv_enroll_incl, C = junior_grad, r = E / C) |>
  mutate(L = Lm(E, lag(E)), cohort = L * log(C / lag(C)), rate = L * log(r / lag(r)), dE = E - lag(E)) |> filter(!is.na(dE))
stopifnot(all(abs(hl$cohort + hl$rate - hl$dE) < 1e-6))
hl_sum <- hl |> summarise(cohort = sum(cohort), rate = sum(rate), net = sum(dE))
write_csv(hl, "results/henan_lmdi.csv")

# ---- 4. 河南学龄人口推演 / cohort projection ----
r_pj <- mean(c(168.74 / 172.38, 170.07 / 173.56, 168.65 / 173.76))   # 小学招生 → 6 年后初中招生
r_bp <- 113.74 / 120.0                                                  # 2019 年出生 → 2025 年小学招生
births <- tibble(year = 2019:2025, b = c(120.0, 91.7, 79.3, 73.3, 69.5, 76.2, 61.1))
pj <- bind_rows(
  H |> filter(year %in% 2023:2025) |> transmute(year = year + 3, jg = junior_enroll, src = "初中在校队列"),
  H |> filter(year %in% 2020:2025) |> transmute(year = year + 9, jg = primary_enroll * r_pj, src = "小学在校队列"),
  births |> filter(year >= 2020) |> transmute(year = year + 15, jg = b * r_bp * r_pj, src = "出生队列")) |> arrange(year)
obs <- H |> transmute(year, jg = junior_grad, src = "观测")
hp <- bind_rows(obs, pj) |> mutate(idx = jg / H$junior_grad[H$year == 2025])
cont_h <- H$upper_enroll[H$year == 2025] / H$junior_grad[H$year == 2025]
share_h <- H$sv_share_enroll_pct[H$year == 2025] / 100
hp <- hp |> mutate(sv_hold = ifelse(src == "观测", NA, jg * cont_h * share_h))
# 全国对照：初中毕业生指数（2025 = 1）/ national index
nat_idx <- bind_rows(N |> filter(year >= 2017) |> transmute(year, jg = junior_grad),
                     PJ |> distinct(year, junior) |> transmute(year, jg = junior)) |>
  mutate(idx = jg / N$junior_grad[N$year == 2025])
write_csv(hp, "results/henan_projection.csv")
summ <- tibble(r_pj = r_pj, r_bp = r_bp, cont_2025 = cont_h, share_2025 = share_h,
               jg_peak = max(hp$jg), peak_year = hp$year[which.max(hp$jg)], jg_2040 = hp$jg[hp$year == 2040],
               idx_2040 = hp$idx[hp$year == 2040], nat_idx_2040 = nat_idx$idx[nat_idx$year == 2040],
               sv_2025 = H$sv_enroll_incl[H$year == 2025], sv_hold_2040 = hp$sv_hold[hp$year == 2040],
               henan_share_junior_2025 = H$junior_grad[H$year == 2025] / N$junior_grad[N$year == 2025],
               lmdi_cohort = hl_sum$cohort, lmdi_rate = hl_sum$rate, lmdi_net = hl_sum$net)
write_csv(summ, "results/henan_summary.csv")

# ================= 图 10：河南专题 / Figure 10 =================
HN <- PAL[["vu"]]; NAc <- "grey45"
a_dat <- bind_rows(cmp |> transmute(year, v = h_share, who = "河南"), cmp |> transmute(year, v = n_share, who = "全国")) |> filter(!is.na(v))
p_a <- ggplot(a_dat, aes(year, v, colour = who)) +
  geom_line(linewidth = 0.75) + geom_point(size = 1.4) +
  geom_text(data = a_dat |> filter(year == 2025), aes(label = percent(v, 0.1)), vjust = -0.9, size = 2, family = FONT, show.legend = FALSE) +
  scale_colour_manual(values = c(河南 = HN, 全国 = NAc), name = NULL) +
  scale_y_continuous(labels = percent_format(1), limits = c(0.28, 0.46)) + scale_x_continuous(breaks = 2017:2025, labels = function(x) ifelse(x %% 2 == 1, x, "")) +
  labs(x = NULL, y = "中职（含技工）占高中阶段招生", title = "河南中职份额：由高于全国转为低于全国", tag = "a") +
  theme_pub() + theme(legend.position = c(0.82, 0.88))

p_b <- ggplot(rk, aes(pr, lab)) +
  annotate("rect", xmin = -Inf, xmax = 0.333, ymin = -Inf, ymax = Inf, fill = "grey95") +
  geom_line(aes(group = lab), colour = "grey70", linewidth = 0.6) +
  geom_point(aes(colour = factor(year)), size = 2.2) +
  scale_colour_manual(values = c(`2018` = "grey65", `2024` = HN), name = NULL) +
  scale_x_continuous(labels = percent_format(1), limits = c(0, 1), breaks = c(0, .25, .5, .75, 1)) +
  labs(x = "31 省百分位（0 = 最低，100% = 最高）", y = NULL, title = "河南在 31 省中的位次", subtitle = "灰底为后三分之一", tag = "b") +
  theme_pub() + theme(legend.position = "top", legend.justification = "left", panel.grid.major.y = element_blank())

hl_long <- hl |> select(year, `队列规模效应` = cohort, `分流率效应` = rate) |> pivot_longer(-year)
p_c <- ggplot(hl_long, aes(year, value, fill = name)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.2) +
  geom_point(data = hl, aes(year, dE), inherit.aes = FALSE, shape = 23, size = 1.7, fill = "white") +
  scale_fill_manual(values = c(`队列规模效应` = PAL[["gh"]], `分流率效应` = HN), name = NULL) +
  scale_x_continuous(breaks = 2018:2025, labels = function(x) ifelse(x %% 2 == 0, x, "")) +
  labs(x = NULL, y = "河南中职（含技工）招生年变化（万人）", title = "河南 LMDI：分流率下降抵消人口红利",
       subtitle = sprintf("2017–2025：队列 %+.1f 万，分流率 %+.1f 万，净 %+.1f 万", hl_sum$cohort, hl_sum$rate, hl_sum$net), tag = "c") +
  theme_pub() + theme(legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, -4, 0))

d_dat <- bind_rows(hp |> transmute(year, idx, who = "河南", src), nat_idx |> transmute(year, idx, who = "全国", src = NA)) |> filter(year <= 2040)
p_d <- ggplot(d_dat, aes(year, idx, colour = who)) +
  annotate("rect", xmin = 2025.5, xmax = 2040.5, ymin = -Inf, ymax = Inf, fill = "grey95") +
  geom_hline(yintercept = 1, linewidth = 0.25, linetype = "22") +
  geom_line(linewidth = 0.75) + geom_point(data = d_dat |> filter(who == "河南"), aes(shape = src), size = 1.5, fill = "white") +
  scale_shape_manual(values = c(观测 = 16, 初中在校队列 = 15, 小学在校队列 = 17, 出生队列 = 21), name = "河南推演依据",
                     breaks = c("观测", "初中在校队列", "小学在校队列", "出生队列"), na.translate = FALSE) +
  scale_colour_manual(values = c(河南 = HN, 全国 = NAc), name = NULL) +
  annotate("text", x = 2040, y = summ$idx_2040 - 0.07, label = sprintf("河南 %.2f", summ$idx_2040), hjust = 1, size = 2.1, family = FONT, colour = HN) +
  annotate("text", x = 2040, y = summ$nat_idx_2040 + 0.13, label = sprintf("全国 %.2f", summ$nat_idx_2040), hjust = 1, size = 2.1, family = FONT, colour = NAc) +
  scale_y_continuous(limits = c(0.2, 1.25)) + scale_x_continuous(breaks = seq(2017, 2040, 4)) +
  labs(x = NULL, y = "初中毕业生指数（2025 = 1）", title = "河南学龄人口“断崖”更陡", tag = "d") +
  theme_pub() + theme(legend.position = c(0.3, 0.28), legend.box = "horizontal", legend.key.size = unit(2.5, "mm"))

e_dat <- H |> filter(!is.na(hv_enroll_zk)) |> select(year, `高职（专科）` = hv_enroll_zk, `本科（普通+职业）` = ug_enroll) |> pivot_longer(-year)
p_e <- ggplot(e_dat, aes(year, value, fill = name)) +
  geom_col(position = position_dodge(0.75), width = 0.7) +
  geom_text(aes(label = round(value, 1)), position = position_dodge(0.75), vjust = -0.4, size = 1.8, family = FONT) +
  geom_text(data = H |> filter(year >= 2018), aes(year, 69, label = paste0(round(ger_higher), "%")), inherit.aes = FALSE,
            size = 1.9, family = FONT, colour = "grey30") +
  annotate("text", x = 2017.45, y = 69, label = "毛入学率", hjust = 1, size = 1.9, family = FONT, colour = "grey30") +
  scale_fill_manual(values = c(`高职（专科）` = PAL[["hv"]], `本科（普通+职业）` = PAL[["sv"]]), name = NULL) +
  scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) + scale_x_continuous(breaks = 2018:2025) +
  coord_cartesian(clip = "off") +
  labs(x = NULL, y = "招生（万人）", title = "河南高等教育扩张以高职为主体",
       subtitle = "顶部数字为高等教育毛入学率", tag = "e") +
  theme_pub() + theme(legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, -4, 0))

f_dat <- P |> filter(year == 2024) |> mutate(hn = region == "河南")
p_f <- ggplot(f_dat, aes(hv_per_10k, sv_equip_per_stu / 1000)) +
  geom_point(aes(colour = hn, size = hn)) +
  ggrepel::geom_text_repel(data = f_dat |> filter(hn | hv_per_10k > 150 | sv_equip_per_stu < 6500 | sv_equip_per_stu > 30000),
                           aes(label = region, colour = hn), size = 2, family = FONT, segment.size = 0.15, seed = 3) +
  scale_colour_manual(values = c(`TRUE` = HN, `FALSE` = "grey55"), guide = "none") +
  scale_size_manual(values = c(`TRUE` = 3, `FALSE` = 1.5), guide = "none") +
  scale_y_log10(breaks = c(3, 5, 10, 20, 50)) +
  labs(x = "每万人高职（专科）在校生", y = "中职生均设备值（千元，对数轴）", title = "“规模大、条件薄”：河南的结构性位置（2024）", tag = "f") +
  theme_pub()
fig10 <- (p_a | p_b) / (p_c | p_d) / (p_e | p_f)
save_fig(with_src(fig10, "henan"), "Fig10_henan", 183, 225)
print(summ, width = Inf); print(rk |> select(year, var, pr, val) |> pivot_wider(names_from = year, values_from = c(pr, val)), width = Inf)
print(hl); print(hp, n = 40)
