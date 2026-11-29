# ============================================================
# Scientific question / 科学问题:
#   职业教育的结构性矛盾体现在哪些维度？经费是否与普高"同等重要"？扩招是否以办学质量为代价？
#   产教融合的师资基础是否在加强？专业结构是否追随产业结构？管理体制是否割裂？
#   Structural tensions: fiscal parity, expansion–quality trade-off, industry teachers,
#   major–industry alignment, dual governance (MOE vs MOHRSS technician schools).
# Input / 输入: results/national_series_harmonised.csv; data/majors_long.csv; data/interim/gdp_panel.csv
# Output / 输出: results/structure_*.csv; Fig5_structural_problems
# Key assumptions / 关键假设: 专业大类按"主要对接产业"归入三次产业与数字类（见 MAJOR_SECTOR）
# ============================================================
source("R/00_setup.R")
N <- read_csv("results/national_series_harmonised.csv", show_col_types = FALSE)
FS <- read_csv("results/national_fiscal_parity.csv", show_col_types = FALSE)
MJ <- read_csv("data/majors_long.csv", show_col_types = FALSE)
G <- read_csv("data/interim/gdp_panel.csv", show_col_types = FALSE)

# ---- 专业大类→产业归类（2021 版目录与 2015 版高职目录名称相近）/ major → sector ----
MAJOR_SECTOR <- function(m) case_when(
  grepl("农林牧渔", m) ~ "第一产业类",
  grepl("资源环境|能源|土木|水利|装备制造|加工制造|生物与化工|石油化工|轻工纺织|轻纺食品|食品药品", m) ~ "第二产业类",
  grepl("电子|信息", m) ~ "电子与信息类",
  TRUE ~ "其他第三产业类")
MJ <- MJ |> mutate(sector = MAJOR_SECTOR(major)) |> group_by(level, year) |>
  mutate(share = enroll / sum(enroll)) |> ungroup()
sec_share <- MJ |> group_by(level, year, sector) |> summarise(share = sum(share), .groups = "drop")
write_csv(sec_share, "results/structure_major_sector_share.csv")
va <- G |> group_by(year) |> summarise(va2 = sum(va2) / sum(gdp), va1 = sum(va1) / sum(gdp))
align <- sec_share |> filter(sector == "第二产业类") |> left_join(va, by = "year") |>
  mutate(gap_pp = (share - va2) * 100)
write_csv(align, "results/structure_alignment_secondary.csv")

# 高职专业结构变化 2017→2022（同一目录体系）/ higher-voc major shift
hv_shift <- MJ |> filter(level == "高职专科", year %in% c(2017, 2022)) |>
  mutate(major = sub("电子与信息", "电子信息", major)) |>
  select(major, sector, year, share, enroll) |> pivot_wider(names_from = year, values_from = c(share, enroll)) |>
  mutate(dpp = (share_2022 - share_2017) * 100, growth = enroll_2022 / enroll_2017 - 1) |> arrange(dpp)
write_csv(hv_shift, "results/structure_hv_major_shift.csv")
sv_shift <- MJ |> filter(level == "中职", year %in% c(2021, 2024)) |>
  select(major, sector, year, share, enroll) |> pivot_wider(names_from = year, values_from = c(share, enroll)) |>
  mutate(dpp = (share_2024 - share_2021) * 100, growth = enroll_2024 / enroll_2021 - 1) |> arrange(dpp)
write_csv(sv_shift, "results/structure_sv_major_shift.csv")
# 专业结构变动的 Duncan 相异指数 / Duncan dissimilarity between years
dis <- function(a, b) 0.5 * sum(abs(a - b))
diss <- tibble(level = c("高职 2017→2022", "中职 2021→2024"),
               D = c(dis(hv_shift$share_2017, hv_shift$share_2022), dis(sv_shift$share_2021, sv_shift$share_2024)))
write_csv(diss, "results/structure_major_dissimilarity.csv")

# ================= 图 5 / Figure 5 =================
fp <- FS |> select(year, `中职/普高` = sv_gh, `中职/普通高校` = sv_he) |> pivot_longer(-year)
f5a <- ggplot(fp, aes(year, value, colour = name)) +
  geom_hline(yintercept = 1, linetype = "22", linewidth = 0.3) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.3) +
  geom_text(data = fp |> filter(year %in% c(2017, 2023)), aes(label = sprintf("%.2f", value)), vjust = -0.8, size = 2.1,
            family = FONT, show.legend = FALSE) +
  scale_colour_manual(values = c(`中职/普高` = PAL[["sv"]], `中职/普通高校` = PAL[["hv"]]), name = NULL) +
  scale_x_continuous(breaks = 2017:2023, labels = function(x) ifelse(x %% 2 == 1, x, ""), expand = expansion(add = 0.4)) + scale_y_continuous(limits = c(0.6, 1.08)) +
  labs(x = NULL, y = "生均一般公共预算教育经费之比", title = "财政“平价”逆转", subtitle = "1 = 与比较对象持平", tag = "a") +
  theme_pub() + theme(legend.position = c(0.7, 0.2))

st <- N |> filter(year >= 2012) |> select(year, `中职` = sv_ratio_st, `高职（专科）` = hv_ratio_st) |>
  pivot_longer(-year) |> filter(!is.na(value))
f5b <- ggplot(st, aes(year, value, colour = name)) +
  annotate("rect", xmin = 2018.5, xmax = 2021.5, ymin = -Inf, ymax = Inf, fill = PAL[["hv"]], alpha = 0.08) +
  annotate("text", x = 2020, y = 24.6, label = "高职扩招\n2019–2021", size = 2, family = FONT, colour = PAL[["hv"]], lineheight = 0.9) +
  geom_hline(yintercept = 18, linetype = "22", linewidth = 0.3, colour = "grey50") +
  annotate("text", x = 2012, y = 17.4, label = "高职合格标准 18:1", hjust = 0, size = 1.9, family = FONT, colour = "grey40") +
  geom_line(linewidth = 0.7) + geom_point(size = 1.2) +
  scale_colour_manual(values = c(`中职` = PAL[["sv"]], `高职（专科）` = PAL[["hv"]]), name = NULL) +
  scale_x_continuous(breaks = seq(2012, 2025, 2), expand = expansion(add = 0.5)) +
  labs(x = NULL, y = "生师比（学生数/专任教师）", title = "规模—质量权衡", subtitle = "中职生师比的改善主要源于生源收缩", tag = "b") +
  theme_pub() + theme(legend.position = c(0.86, 0.88))

tchr <- bind_rows(
  N |> filter(year >= 2017, !is.na(sv_ext_total)) |> transmute(year, value = sv_ext_total / sv_teachers, name = "校外教师+行业导师/专任教师"),
  N |> filter(!is.na(dual_teacher_share_new)) |> transmute(year, value = dual_teacher_share_new / 100, name = "“双师型”占专业课教师（2021 新口径）"))
f5c <- ggplot(tchr, aes(year, value, colour = name)) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.3) +
  geom_text(data = tchr |> group_by(name) |> filter(year %in% range(year)), aes(label = percent(value, 0.1)),
            vjust = -0.9, size = 2, family = FONT, show.legend = FALSE) +
  scale_colour_manual(values = c(PAL[["tech"]], PAL[["extra"]]), name = NULL) +
  scale_y_continuous(labels = percent_format(1), limits = c(0, 0.7)) + scale_x_continuous(breaks = 2017:2025) +
  labs(x = NULL, y = "比例", title = "产教融合师资：“证书化”快于“引企入教”", tag = "c") +
  theme_pub() + theme(legend.position = c(0.5, 0.45))

sec_col <- c("第一产业类" = PAL[["tech"]], "第二产业类" = PAL[["sv"]], "电子与信息类" = PAL[["extra"]], "其他第三产业类" = PAL[["hv"]])
hv_p <- hv_shift |> mutate(major = sub("大类$", "", major), major = factor(major, levels = major))
f5d <- ggplot(hv_p, aes(dpp, major, fill = sector)) +
  geom_vline(xintercept = 0, linewidth = 0.3) +
  geom_col(width = 0.7) +
  geom_text(aes(x = 3.4, label = sprintf("%+.0f%%", growth * 100)), hjust = 1, size = 1.9, family = FONT, colour = "grey25") +
  annotate("text", x = 3.4, y = 19.9, label = "招生增幅", hjust = 1, size = 1.9, family = FONT, colour = "grey40") +
  scale_fill_manual(values = sec_col, name = NULL) +
  scale_x_continuous(limits = c(-5.4, 3.5)) + coord_cartesian(clip = "off") +
  labs(x = "招生占比变化（百分点）", y = NULL, title = "高职专业结构调整（2017→2022）", tag = "d") +
  theme_pub(8) + theme(legend.position = c(0.25, 0.75), panel.grid.major.y = element_blank())

al <- align |> mutate(lv = ifelse(level == "中职", "中职（第二产业类专业）", "高职专科（第二产业类专业）"))
va_line <- va |> filter(year <= 2024)
f5e <- ggplot() +
  geom_line(data = va_line, aes(year, va2), colour = "grey20", linewidth = 0.7, linetype = "22") +
  geom_text(data = va_line |> filter(year == 2017), aes(year, va2, label = "第二产业增加值占比"), vjust = -0.8, hjust = 0,
            size = 2, family = FONT) +
  geom_line(data = al, aes(year, share, colour = lv), linewidth = 0.7) + geom_point(data = al, aes(year, share, colour = lv), size = 1.2) +
  geom_vline(xintercept = 2020.5, linewidth = 0.25, linetype = "dotted", colour = "grey50") +
  annotate("text", x = 2020.6, y = 0.29, label = "中职专业目录\n2021 版切换", hjust = 0, size = 1.9, family = FONT, colour = "grey40") +
  scale_colour_manual(values = c("中职（第二产业类专业）" = PAL[["sv"]], "高职专科（第二产业类专业）" = PAL[["hv"]]), name = NULL) +
  scale_y_continuous(labels = percent_format(1), limits = c(0.1, 0.47)) + scale_x_continuous(breaks = 2017:2024, labels = function(x) ifelse(x %% 2 == 1, x, "")) +
  labs(x = NULL, y = "占比", title = "专业结构与产业结构的错位", tag = "e") + theme_pub() +
  theme(legend.position = "top", legend.justification = "left", legend.direction = "vertical")

ts <- N |> filter(year >= 2012) |> transmute(year, tech_share)
f5f <- ggplot(ts, aes(year, tech_share)) +
  geom_area(fill = PAL[["tech"]], alpha = 0.18) + geom_line(colour = PAL[["tech"]], linewidth = 0.7) + geom_point(colour = PAL[["tech"]], size = 1.2) +
  geom_text(data = ts |> filter(year %in% c(2012, 2025)), aes(label = percent(tech_share, 0.1)), vjust = -0.9, size = 2.1, family = FONT) +
  scale_y_continuous(labels = percent_format(1), limits = c(0, 0.36), expand = c(0, 0)) +
  scale_x_continuous(breaks = seq(2012, 2025, 2), expand = expansion(add = 0.6)) +
  labs(x = NULL, y = "技工学校占中职招生比例", title = "“双轨”管理：人社系统份额上升", subtitle = "2025 年技工招生由统计公报与教育部数据推算", tag = "f") +
  theme_pub()
fig5 <- (f5a | f5b) / (f5c | f5d) / (f5e | f5f)
save_fig(with_src(fig5, "moe"), "Fig5_structural_problems", 183, 215)
print(FS); print(align); print(diss); print(hv_shift |> select(major, dpp, growth) |> mutate(across(where(is.numeric), ~ round(.x, 3))))
print(sv_shift |> select(major, dpp, growth) |> mutate(across(where(is.numeric), ~ round(.x, 3))))
