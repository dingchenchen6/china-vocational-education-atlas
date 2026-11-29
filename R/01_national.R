# ============================================================
# Scientific question / 科学问题:
#   2012–2025 年中国职业教育的规模与结构如何演变？中职招生变化在多大程度上源于
#   人口队列（初中毕业生规模）而非升学分流率（政策与需求）？
#   How did TVET scale/structure evolve, and how much of the change in secondary-TVET
#   intake is demographic (cohort size) versus behavioural/policy (transition rate)?
# Objective / 分析目标: 全国序列整合、分段回归断点、LMDI 分解、重心指数、财政平价
# Input / 输入: data/raw_manual/*.csv; data/national_moe_tables_2017_2024.csv
# Workflow / 流程: 1 整合 2 断点检验 3 LMDI 4 指数 5 导出结果与图1
# Key assumptions / 关键假设: 中职招生 ≈ 初中毕业生 × 分流率（含少量往届/社会生源，作为分流率的一部分）
# Packages / 主要包: segmented, ggplot2, patchwork
# Output / 输出: results/national_*.csv; figures/*/Fig1_national_dynamics.*
# ============================================================
source("R/00_setup.R")
suppressPackageStartupMessages(library(segmented))
select <- dplyr::select  # 防止 MASS::select 屏蔽 / avoid masking

# ---- 1. 整合全国序列 / assemble national series ----
B <- read_csv("data/raw_manual/national_bulletin_series.csv", show_col_types = FALSE)
M <- read_csv("data/national_moe_tables_2017_2024.csv", show_col_types = FALSE)
TS <- read_csv("data/raw_manual/nbs_technician_schools_2010_2024.csv", show_col_types = FALSE)
FS <- read_csv("data/raw_manual/fiscal_per_student.csv", show_col_types = FALSE)
N <- B |>
  select(-tech_enroll, -tech_students) |>
  left_join(TS |> select(year, tech_enroll = enrollment_10k, tech_students = students_10k,
                         tech_schools = schools), by = "year") |>
  left_join(M |> transmute(year, hv_enroll = hv_enroll / 1e4, hv_students = hv_students / 1e4,
                           vu_enroll_t = vu_enroll / 1e4, sv_teachers = sv_teachers / 1e4,
                           sv_ext_total = (sv_ext_teachers + sv_industry_mentors) / 1e4,
                           sv_equip = sv_equip_10k, sv_students_t = sv_students / 1e4), by = "year") |>
  mutate(
    # 口径协调：2012–2020 公报含技工 → 扣除技工得教育部口径；2021+ 反向加总
    # Harmonise caliber across the 2021 statistical break (technician schools moved out)
    sv_enroll_moe = coalesce(sv_enroll_moe, sv_enroll_incl_tech - tech_enroll),
    sv_enroll_incl = coalesce(sv_enroll_incl_tech, sv_enroll_moe + tech_enroll),
    sv_students_moe = coalesce(sv_students_moe, sv_students_incl_tech - tech_students),
    hv_enroll = if_else(year == 2025, 551.70, hv_enroll),
    vu_enroll = coalesce(vu_enroll, vu_enroll_t),
    share_sv_moe = sv_enroll_moe / (sv_enroll_moe + gh_enroll),
    share_sv_incl = sv_enroll_incl / (sv_enroll_incl + gh_enroll),
    transition_incl = sv_enroll_incl / junior_grad,          # 中职(含技工)招生/初中毕业生
    transition_gh = gh_enroll / junior_grad,
    tech_share = tech_enroll / sv_enroll_incl,
    births = birth_rate_permille / 1000 * (pop_end_10k + lag(pop_end_10k)) / 2
  )
# 2025 年中职含技工招生来自统计局公报 526.5 万，由此反推技工 = 526.5 - 369.93
N$tech_enroll[N$year == 2025] <- 526.5 - 369.93
N <- N |> mutate(tech_share = tech_enroll / sv_enroll_incl)

# 重心指数：中职=1、高职专科=2、职业本科=3 的招生加权平均层级
# Vocational gravity index: enrollment-weighted mean qualification level
N <- N |> mutate(gravity = (1 * sv_enroll_incl + 2 * hv_enroll + 3 * coalesce(vu_enroll, 0)) /
                   (sv_enroll_incl + hv_enroll + coalesce(vu_enroll, 0)),
                 hv_sv_ratio = hv_enroll / sv_enroll_incl)
write_csv(N, "results/national_series_harmonised.csv")

# ---- 2. 分段回归：中职招生份额的结构断点 / segmented regression ----
dseg <- N |> filter(year >= 2012) |> select(year, share_sv_incl, share_sv_moe)
fit0 <- lm(share_sv_incl ~ year, data = dseg)
dav <- davies.test(fit0, seg.Z = ~year)
fit_seg <- segmented(fit0, seg.Z = ~year, npsi = 2, control = seg.control(n.boot = 200, seed = 1))
bp <- confint(fit_seg)
sl <- slope(fit_seg)$year
sink("results/national_segmented.txt")
cat("Davies test for a change in slope (中职含技工招生份额, 2012–2025):\n"); print(dav)
cat("\nBreakpoints (95% CI):\n"); print(bp)
cat("\nSegment slopes (份额/年):\n"); print(sl)
cat("\nAdj R2:", summary(fit_seg)$adj.r.squared, "\n")
sink()
dseg$fit <- fitted(fit_seg)

# ---- 3. LMDI 分解：ΔE = 队列效应 + 分流率效应 / LMDI decomposition ----
Lm <- function(a, b) ifelse(abs(a - b) < 1e-9, a, (a - b) / (log(a) - log(b)))
lmdi <- N |> filter(year >= 2012) |>
  transmute(year, E = sv_enroll_incl, C = junior_grad, r = E / C) |>
  mutate(L = Lm(E, lag(E)), cohort = L * log(C / lag(C)), rate = L * log(r / lag(r)),
         dE = E - lag(E)) |> filter(!is.na(dE))
stopifnot(all(abs(lmdi$cohort + lmdi$rate - lmdi$dE) < 1e-6))  # 完全分解校验 / exactness
periods <- tibble(period = c("2012–2016", "2016–2020", "2020–2025"),
                  s = c(2012, 2016, 2020), e = c(2016, 2020, 2025))
lmdi_period <- periods |> rowwise() |> mutate(
  cohort = sum(lmdi$cohort[lmdi$year > s & lmdi$year <= e]),
  rate = sum(lmdi$rate[lmdi$year > s & lmdi$year <= e]),
  net = sum(lmdi$dE[lmdi$year > s & lmdi$year <= e])) |> ungroup()
write_csv(lmdi, "results/national_lmdi_annual.csv"); write_csv(lmdi_period, "results/national_lmdi_period.csv")

# ---- 4. 财政平价 / fiscal parity ----
FS <- FS |> mutate(sv_gh = sv_budget_per_student / gh_budget_per_student,
                   sv_he = sv_budget_per_student / he_budget_per_student)
write_csv(FS, "results/national_fiscal_parity.csv")

# ================= 图 1 / Figure 1 =================
pol <- tibble(x = c(2014.5, 2019.1, 2022.0),
              lab = c("2014 现代职教\n发展决定", "2019 职教20条\n+高职扩招", "2021 意见+\n2022 新职教法"))
long_a <- N |> filter(year >= 2012) |>
  transmute(year, gh = gh_enroll, sv_incl = sv_enroll_incl, sv = sv_enroll_moe, hv = hv_enroll, vu = vu_enroll) |>
  pivot_longer(-year) |> filter(!is.na(value))
labs_a <- c(gh = "普通高中", sv_incl = "中职（含技工）", sv = "中职（教育部口径）", hv = "高职（专科）", vu = "职业本科")
cols_a <- c(gh = PAL[["gh"]], sv_incl = PAL[["tech"]], sv = PAL[["sv"]], hv = PAL[["hv"]], vu = PAL[["vu"]])
endlab <- long_a |> group_by(name) |> filter(year == max(year)) |> ungroup() |> arrange(value)
# 末端标签简单避让：相邻至少间隔 48 万人 / spread end labels to avoid overlap
endlab$ly <- endlab$value
for (k in 2:nrow(endlab)) endlab$ly[k] <- max(endlab$ly[k], endlab$ly[k - 1] + 48)
pA <- ggplot(long_a, aes(year, value, colour = name)) +
  geom_vline(xintercept = 2020.5, linetype = "22", linewidth = 0.25, colour = "grey55") +
  annotate("text", x = 2020.4, y = 170, label = "2021 统计口径调整\n（技工学校移出）", hjust = 1, size = 2.1,
           family = FONT, colour = "grey40", lineheight = 0.9) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.1) +
  geom_segment(data = endlab, aes(x = year + 0.1, xend = 2025.55, y = value, yend = ly), linewidth = 0.2) +
  geom_text(data = endlab, aes(x = 2025.65, y = ly, label = paste0(labs_a[name], " ", round(value, 1))),
            hjust = 0, size = 2.15, family = FONT, show.legend = FALSE) +
  scale_colour_manual(values = cols_a, guide = "none") +
  scale_x_continuous(breaks = seq(2012, 2024, 2)) +
  scale_y_continuous(expand = c(0, 0)) + coord_cartesian(xlim = c(2012, 2025.3), ylim = c(0, 1180), clip = "off") +
  labs(x = NULL, y = "招生数（万人）", title = "职业教育招生规模的分化", tag = "a") + theme_pub() +
  theme(plot.margin = margin(5.5, 62, 5.5, 5.5))

seg_long <- dseg |> select(year, `中职（含技工）` = share_sv_incl, `中职（教育部口径）` = share_sv_moe) |>
  pivot_longer(-year)
pB <- ggplot() +
  geom_vline(data = pol, aes(xintercept = x), linewidth = 0.25, colour = "grey70") +
  geom_text(data = pol, aes(x = x, y = 0.205, label = lab), size = 1.85, family = FONT, colour = "grey35",
            lineheight = 0.85, vjust = 0) +
  annotate("rect", xmin = bp[, 2], xmax = bp[, 3], ymin = -Inf, ymax = Inf, fill = PAL[["extra"]], alpha = 0.10) +
  geom_line(data = dseg, aes(year, fit), colour = PAL[["extra"]], linewidth = 0.6, linetype = "solid") +
  geom_point(data = seg_long, aes(year, value, shape = name), size = 1.5, colour = "grey15") +
  scale_shape_manual(values = c(16, 1), name = NULL) +
  scale_y_continuous(labels = percent_format(1), limits = c(0.2, 0.5)) +
  scale_x_continuous(breaks = seq(2012, 2025, 2)) +
  labs(x = NULL, y = "中职占高中阶段招生比例", title = "职普招生比例的结构断点",
       subtitle = sprintf("分段回归断点 %.1f 与 %.1f 年（紫色带为 95%% CI）", bp[1, 1], bp[2, 1]), tag = "b") +
  theme_pub() + theme(legend.position = c(0.75, 0.9))

lm_long <- lmdi |> select(year, `队列规模效应` = cohort, `分流率效应` = rate) |> pivot_longer(-year)
pC <- ggplot(lm_long, aes(year, value, fill = name)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_col(width = 0.72, colour = "white", linewidth = 0.2) +
  geom_point(data = lmdi, aes(year, dE), inherit.aes = FALSE, shape = 23, size = 1.6, fill = "white") +
  scale_fill_manual(values = c(`队列规模效应` = PAL[["gh"]], `分流率效应` = PAL[["sv"]]), name = NULL) +
  scale_x_continuous(breaks = seq(2013, 2025, 2)) +
  labs(x = NULL, y = "中职（含技工）招生年变化（万人）", title = "LMDI 分解：人口还是分流？",
       subtitle = "◇ 为净变化；分解恒等式逐年精确成立", tag = "c") +
  theme_pub() + theme(legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, -4, 0))

pD_dat <- N |> filter(year >= 2017)
pD <- ggplot(pD_dat, aes(year, gravity)) +
  geom_line(colour = PAL[["hv"]], linewidth = 0.7) + geom_point(colour = PAL[["hv"]], size = 1.4) +
  geom_text(aes(label = sprintf("%.2f", gravity)), vjust = -0.9, size = 2.1, family = FONT) +
  scale_x_continuous(breaks = 2017:2025) +
  scale_y_continuous(limits = c(1.35, 1.62)) +
  labs(x = NULL, y = "重心指数", title = "职业教育重心持续上移",
       subtitle = "招生加权平均培养层级（1=中职，2=专科，3=本科）", tag = "d") + theme_pub()
fig1 <- (pA | pB) / (pC | pD)
save_fig(with_src(fig1, "moe"), "Fig1_national_dynamics", 183, 150)

# 关键数字摘要 / key numbers
key <- list(
  share_incl_2012 = dseg$share_sv_incl[dseg$year == 2012], share_incl_2025 = dseg$share_sv_incl[dseg$year == 2025],
  share_moe_2025 = dseg$share_sv_moe[dseg$year == 2025],
  gravity_2017 = N$gravity[N$year == 2017], gravity_2025 = N$gravity[N$year == 2025])
print(key); print(lmdi_period); print(bp); print(sl)
