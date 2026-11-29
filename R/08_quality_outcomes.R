# ============================================================
# Scientific question / 科学问题:
#   职业教育“教得怎样、出路如何”？教学过程中的师资、证书、流失与条件短板在哪里？
#   学生的升学通道、就业质量与起薪回报如何，与“类型教育”定位是否相称？
#   Teaching-process bottlenecks and student outcomes (progression, employment, wages).
# Input / 输入: data/panel_province_2017_2024.csv; data/national_moe_tables_2017_2024.csv;
#               data/raw_manual/outcomes_progression_wages.csv; results/national_series_harmonised.csv
# Workflow / 流程: 1 全国质量指标 2 年级巩固率（流失代理）省际分布 3 条件“双短板”象限
#                  4 升学：专升本比例、五年制贯通、职业本科目标差距 5 起薪：高职/本科/农民工
# Key assumptions / 关键假设:
#   (1) 年级巩固率 = t 年二年级在校生 / (t-1) 年一年级在校生，含转学与学制差异，只作流失代理；
#   (2) 证书获得率在 2021 年口径由“职业资格证书”改为“职业类证书”，前后不可直接比较；
#   (3) 麦可思起薪为抽样调查估计，非全口径统计；农民工月均收入为全体农民工（非起薪）。
# Packages / 主要包: ggplot2, patchwork
# Output / 输出: results/quality_*.csv; results/outcomes_*.csv; Fig8_teaching_quality; Fig9_progression_wages
# ============================================================
source("R/00_setup.R")
select <- dplyr::select
P <- read_csv("data/panel_province_2017_2024.csv", show_col_types = FALSE)
M <- read_csv("data/national_moe_tables_2017_2024.csv", show_col_types = FALSE)
N <- read_csv("results/national_series_harmonised.csv", show_col_types = FALSE)
O <- read_csv("data/raw_manual/outcomes_progression_wages.csv", show_col_types = FALSE)
ov <- function(k) O |> filter(indicator == k) |> select(year, value)

# ---- 1. 全国教学质量指标 / national quality indicators ----
Q <- M |> arrange(year) |> transmute(year,
  cert = sv_grad_cert / sv_grad, ret12 = sv_g2 / lag(sv_g1), ret23 = sv_g3 / lag(sv_g2),
  senior = tq_senior / tq_total, untitled = tq_untitled / tq_total, postgrad = tq_postgrad / tq_total,
  subba = tq_subbachelor / tq_total, equip = sv_equip_10k * 1e4 / sv_students, st = sv_students / sv_teachers)
write_csv(Q, "results/quality_national.csv")

# ---- 2. 年级巩固率省际分布 / provincial retention ----
R <- P |> filter(!is.na(retention_g12)) |> select(region, region4, year, retention_g12, retention_g23)
ret_sum <- R |> group_by(year) |> summarise(med = median(retention_g12), q1 = quantile(retention_g12, .25),
                                            q3 = quantile(retention_g12, .75), min = min(retention_g12), .groups = "drop")
write_csv(R, "results/quality_retention_province.csv")

# ---- 3. 条件双短板（2024）/ dual deficit quadrant ----
D24 <- P |> filter(year == 2024) |> transmute(region, region4, equip = sv_equip_per_stu / 1000, st = sv_stu_teacher,
                                             students = sv_students / 1e4)
eq_med <- median(D24$equip); st_med <- median(D24$st)
D24 <- D24 |> mutate(quad = case_when(equip < eq_med & st > st_med ~ "双短板", equip < eq_med ~ "设备短板",
                                      st > st_med ~ "师资短板", TRUE ~ "相对充足"))
write_csv(D24, "results/quality_dual_deficit_2024.csv")

# ---- 4. 升学通道 / progression ----
hvg <- bind_rows(M |> transmute(year, hv_grad = hv_grad / 1e4), tibble(year = 2025, hv_grad = 573.36))
PR <- ov("zsb_enroll") |> rename(zsb = value) |> left_join(hvg, by = "year") |>
  left_join(ov("five_year_transfer") |> rename(five = value), by = "year") |>
  mutate(zsb_rate = zsb / hv_grad)
VU <- N |> filter(year >= 2020) |> transmute(year, vu_share = vu_enroll / (vu_enroll + hv_enroll))
write_csv(PR, "results/outcomes_progression.csv"); write_csv(VU, "results/outcomes_vu_share.csv")

# ---- 5. 起薪与收入 / wages ----
W <- bind_rows(ov("hv_start_wage") |> mutate(s = "高职毕业生（半年后月收入）"),
               ov("ug_start_wage") |> mutate(s = "本科毕业生（半年后月收入）"),
               ov("migrant_monthly_income") |> mutate(s = "农民工月均收入（全体）"))
prem <- W |> pivot_wider(names_from = s, values_from = value) |>
  mutate(ug_premium = `本科毕业生（半年后月收入）` / `高职毕业生（半年后月收入）` - 1,
         hv_vs_migrant = `高职毕业生（半年后月收入）` / `农民工月均收入（全体）` - 1)
write_csv(prem, "results/outcomes_wages.csv")
cagr_hv <- (4683 / 2731)^(1 / 11) - 1

# ================= 图 8：教学质量与难点 / Figure 8 =================
f8a_dat <- Q |> select(year, `毕业生获证率` = cert, `一→二年级巩固率` = ret12, `二→三年级巩固率` = ret23) |>
  pivot_longer(-year) |> filter(!is.na(value))
f8a <- ggplot(f8a_dat, aes(year, value, colour = name)) +
  annotate("rect", xmin = 2020.5, xmax = 2024.4, ymin = -Inf, ymax = Inf, fill = "grey93") +
  annotate("text", x = 2022.45, y = 0.47, label = "2021 年起证书改按“职业类证书”统计", size = 1.9, family = FONT, colour = "grey35") +
  geom_line(linewidth = 0.7) + geom_point(size = 1.3) +
  geom_text(data = f8a_dat |> group_by(name) |> filter(year == max(year)), aes(label = percent(value, 0.1)),
            hjust = -0.15, size = 2, family = FONT, show.legend = FALSE) +
  scale_colour_manual(values = c(`毕业生获证率` = PAL[["extra"]], `一→二年级巩固率` = PAL[["sv"]], `二→三年级巩固率` = PAL[["tech"]]), name = NULL) +
  scale_y_continuous(labels = percent_format(1), limits = c(0.45, 1)) +
  scale_x_continuous(breaks = 2017:2024, labels = function(x) ifelse(x %% 2 == 1, x, ""), expand = expansion(add = c(0.3, 0.9))) +
  labs(x = NULL, y = "比例", title = "过程质量：获证率与年级巩固率",
       subtitle = "全国中职；约一成学生未能升入二年级（流失代理）", tag = "a") +
  theme_pub() + theme(legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, -4, 0))

tq <- M |> filter(year %in% c(2017, 2024)) |>
  transmute(year = factor(year), `高级职称（副高及以上）` = tq_senior / tq_total, `未定职级` = tq_untitled / tq_total,
            `研究生学历` = tq_postgrad / tq_total, `专科及以下学历` = tq_subbachelor / tq_total) |>
  pivot_longer(-year) |> mutate(name = factor(name, levels = rev(c("高级职称（副高及以上）", "未定职级", "研究生学历", "专科及以下学历"))))
f8b <- ggplot(tq, aes(value, name, fill = year)) +
  geom_col(position = position_dodge(0.7), width = 0.62) +
  geom_text(aes(label = percent(value, 0.1)), position = position_dodge(0.7), hjust = -0.12, size = 2, family = FONT) +
  scale_fill_manual(values = c(`2017` = "grey70", `2024` = PAL[["sv"]]), name = NULL) +
  scale_x_continuous(labels = percent_format(1), limits = c(0, 0.31), expand = c(0, 0)) +
  labs(x = "占专任教师比例", y = NULL, title = "师资结构：学历升级、职称收窄",
       subtitle = "“未定职级”比例翻倍，反映新进教师积压", tag = "b") +
  theme_pub() + theme(legend.position = c(0.85, 0.2), panel.grid.major.y = element_blank())

f8c <- ggplot(R, aes(factor(year), retention_g12)) +
  geom_hline(yintercept = 1, linewidth = 0.25, linetype = "22", colour = "grey50") +
  geom_boxplot(width = 0.55, outlier.shape = NA, fill = "grey95", colour = "grey45", linewidth = 0.3) +
  geom_point(position = position_jitter(width = 0.13, height = 0, seed = 1), size = 0.9, colour = "grey55", alpha = 0.7) +
  geom_point(data = R |> filter(region == "河南"), colour = PAL[["vu"]], size = 2.2) +
  geom_line(data = R |> filter(region == "河南"), aes(group = 1), colour = PAL[["vu"]], linewidth = 0.6) +
  annotate("text", x = 7.35, y = R$retention_g12[R$region == "河南" & R$year == 2024] - 0.03, label = "河南", colour = PAL[["vu"]],
           size = 2.3, family = FONT, hjust = 1) +
  scale_y_continuous(labels = percent_format(1)) +
  labs(x = NULL, y = "一→二年级巩固率", title = "省际巩固率：多数省份 85%–95%",
       subtitle = "箱线为 31 省分布（点为各省）；红线为河南", tag = "c") + theme_pub()

f8d <- ggplot(D24, aes(equip, st)) +
  geom_vline(xintercept = eq_med, linewidth = 0.25, linetype = "22", colour = "grey50") +
  geom_hline(yintercept = st_med, linewidth = 0.25, linetype = "22", colour = "grey50") +
  annotate("text", x = 2.6, y = 36.5, label = "双短板区", hjust = 0, size = 2.2, family = FONT, colour = PAL[["vu"]], fontface = "bold") +
  geom_point(aes(size = students, fill = quad), shape = 21, colour = "white", stroke = 0.3, alpha = 0.9) +
  ggrepel::geom_text_repel(aes(label = region), size = 1.95, family = FONT, segment.size = 0.15, max.overlaps = 20,
                           seed = 2, fontface = ifelse(D24$region == "河南", "bold", "plain")) +
  scale_x_log10(breaks = c(3, 5, 10, 20, 50)) +
  scale_fill_manual(values = c("双短板" = PAL[["vu"]], "设备短板" = PAL[["hv"]], "师资短板" = PAL[["extra"]], "相对充足" = PAL[["sv"]]), name = NULL) +
  scale_size_area(max_size = 6, breaks = c(20, 60, 100), name = "在校生（万人）") +
  labs(x = "中职生均教学仪器设备值（千元，对数轴）", y = "中职生师比", title = "办学条件的“双短板”省份（2024）",
       subtitle = "虚线为 31 省中位数", tag = "d") +
  guides(fill = guide_legend(override.aes = list(size = 3)), size = guide_legend(override.aes = list(fill = "grey60"))) +
  theme_pub() + theme(legend.position = "right", legend.box = "vertical", legend.key.size = unit(2.5, "mm"))
fig8 <- (f8a | f8b) / (f8c | f8d) + plot_layout(heights = c(1, 1.15))
save_fig(with_src(fig8, "prov"), "Fig8_teaching_quality", 183, 165)

# ================= 图 9：升学、就业与收入 / Figure 9 =================
tr <- N |> filter(year >= 2012) |> transmute(year, `中职（含技工）分流率` = transition_incl, `普高升学比例` = gh_enroll / junior_grad)
f9a <- ggplot(tr |> pivot_longer(-year), aes(year, value, colour = name)) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.2) +
  geom_line(data = ov("junior_to_upper_rate") |> filter(year >= 2012), aes(year, value / 100), inherit.aes = FALSE,
            colour = "grey30", linetype = "22", linewidth = 0.5) +
  annotate("text", x = 2012.2, y = 0.97, label = "初中升高中阶段升学率（官方，至 2020）", hjust = 0, size = 1.9, family = FONT, colour = "grey30") +
  scale_colour_manual(values = c(`中职（含技工）分流率` = PAL[["tech"]], `普高升学比例` = PAL[["gh"]]), name = NULL) +
  scale_y_continuous(labels = percent_format(1), limits = c(0.25, 1)) + scale_x_continuous(breaks = seq(2012, 2025, 2)) +
  labs(x = NULL, y = "占当年初中毕业生比例", title = "初中后去向：普高吸纳新增学龄人口", tag = "a") +
  theme_pub() + theme(legend.position = c(0.3, 0.12))

f9b <- ggplot(PR, aes(year)) +
  geom_col(aes(y = zsb_rate), fill = PAL[["hv"]], width = 0.62) +
  geom_text(aes(y = zsb_rate, label = percent(zsb_rate, 0.1)), vjust = -0.5, size = 2, family = FONT) +
  scale_y_continuous(labels = percent_format(1), limits = c(0, 0.22), expand = c(0, 0)) + scale_x_continuous(breaks = 2019:2025) +
  labs(x = NULL, y = "专升本招生 / 当年高职毕业生", title = "专升本：2020 年扩容后回落",
       subtitle = "专升本含普通本科与职业本科的专科起点招生", tag = "b") + theme_pub()

f9c <- ggplot(VU, aes(year, vu_share)) +
  geom_hline(yintercept = 0.10, colour = PAL[["vu"]], linetype = "22", linewidth = 0.5) +
  annotate("text", x = 2020.1, y = 0.104, label = "2025 年目标 ≥10%（2021 年《意见》）", hjust = 0, vjust = 0, size = 2, family = FONT, colour = PAL[["vu"]]) +
  geom_col(fill = PAL[["vu"]], alpha = 0.75, width = 0.6) +
  geom_text(aes(label = percent(vu_share, 0.1)), vjust = -0.5, size = 2, family = FONT) +
  scale_y_continuous(labels = percent_format(1), limits = c(0, 0.12), expand = c(0, 0)) + scale_x_continuous(breaks = 2020:2025) +
  labs(x = NULL, y = "职业本科 / 高等职业教育招生", title = "职业本科：距 10% 目标约 7 个百分点", tag = "c") + theme_pub()

wcol <- c("高职毕业生（半年后月收入）" = PAL[["hv"]], "本科毕业生（半年后月收入）" = PAL[["sv"]], "农民工月均收入（全体）" = PAL[["gh"]])
f9d <- ggplot(W, aes(year, value, colour = s)) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.6) +
  geom_text(data = W |> filter((s == "高职毕业生（半年后月收入）" & year %in% c(2012, 2023))), aes(label = comma(value)), vjust = 2, size = 2, family = FONT, show.legend = FALSE) +
  geom_text(data = W |> filter((s != "高职毕业生（半年后月收入）" & year %in% c(2023, 2025))), aes(label = comma(value)), vjust = -1, size = 2, family = FONT, show.legend = FALSE) +
  scale_colour_manual(values = wcol, name = NULL) +
  scale_y_continuous(labels = comma, limits = c(2400, 6600)) + scale_x_continuous(breaks = seq(2012, 2025, 2)) +
  labs(x = NULL, y = "元/月（名义）", title = "起薪：高职与农民工平均收入相当",
       subtitle = sprintf("高职起薪年均名义增长 %.1f%%；本科高出 %.0f%%（2023 届）", cagr_hv * 100,
                          prem$ug_premium[prem$year == 2023] * 100), tag = "d") +
  theme_pub() + theme(legend.position = "top", legend.direction = "vertical", legend.justification = "left", legend.margin = margin(0, 0, -6, 0))

emp <- tibble(lab = c("中职就业率（含升学）", "高职就业率", "中职就业对口度", "高职就业对口度", "高职起薪＜6000 元占比", "本科起薪＜6000 元占比"),
              v = c(96, 91, 75.14, 70.56, 81.7, 57.8), grp = c("就业", "就业", "对口", "对口", "收入", "收入"),
              note = c("2021，教育部", "2021，教育部", "2022 届，质量年报", "2022 届，质量年报", "2023 届，麦可思", "2023 届，麦可思")) |>
  mutate(lab = factor(lab, levels = rev(lab)))
f9e <- ggplot(emp, aes(v, lab, fill = grp)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = paste0(v, "%  ", note)), hjust = -0.05, size = 1.95, family = FONT, colour = "grey20") +
  scale_fill_manual(values = c(就业 = PAL[["tech"]], 对口 = PAL[["extra"]], 收入 = PAL[["hv"]]), guide = "none") +
  scale_x_continuous(limits = c(0, 150), breaks = c(0, 25, 50, 75, 100), labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
  labs(x = NULL, y = NULL, title = "“高就业率、中对口、低起薪”", subtitle = "不同来源与口径，仅作量级比较", tag = "e") +
  theme_pub() + theme(panel.grid.major.y = element_blank())
fig9 <- (f9a | f9b) / (f9c | f9d) / f9e + plot_layout(heights = c(1, 1, 0.75))
save_fig(with_src(fig9, "out"), "Fig9_progression_wages", 183, 215)
print(Q, width = Inf); print(PR); print(VU); print(prem, width = Inf); print(table(D24$quad)); print(D24 |> filter(quad == "双短板"))
print(ret_sum); cat("cagr hv:", cagr_hv, "\n")
