# ============================================================
# Objective / 分析目标:
#   为《教育研究》投稿制作期刊图件：灰度（黑白印刷可读）、宋体中文、线型与形状区分序列，
#   每图 2–4 个面板，数值均来自 results/ 与 data/，不另行计算新结果。
#   Journal figures for Jiaoyu Yanjiu: grayscale, Songti labels, line types/shapes
#   instead of colour; all numbers read from results/ and data/.
# Output / 输出: manuscript/jyyj/figures/图1–图5（PNG 600 dpi + PDF）
# ============================================================
source("R/00_setup.R")
select <- dplyr::select
OUT <- "manuscript/jyyj/figures"; dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
JF <- "Songti SC"
G <- c(k = "grey10", m = "grey45", l = "grey70", xl = "grey88")
theme_j <- function(base = 8) {
  theme_classic(base_size = base, base_family = JF) +
    theme(plot.title = element_text(size = base, face = "bold", hjust = 0),
          plot.tag = element_text(size = base + 1, face = "bold"),
          axis.line = element_line(linewidth = 0.3), axis.ticks = element_line(linewidth = 0.3),
          axis.text = element_text(colour = "black", size = base - 0.5), legend.title = element_blank(),
          legend.text = element_text(size = base - 0.8), legend.key.size = unit(3, "mm"),
          legend.background = element_blank(), strip.background = element_blank())
}
save_j <- function(p, name, w, h) {
  ragg::agg_png(file.path(OUT, paste0(name, ".png")), width = w, height = h, units = "mm", res = 600, background = "white"); print(p); invisible(dev.off())
  grDevices::cairo_pdf(file.path(OUT, paste0(name, ".pdf")), width = w / 25.4, height = h / 25.4, family = JF); print(p); invisible(dev.off())
  message("saved ", name)
}
N <- read_csv("results/national_series_harmonised.csv", show_col_types = FALSE)
LP <- read_csv("results/national_lmdi_period.csv", show_col_types = FALSE)

# ---------------- 图1 分析框架 / conceptual framework ----------------
box <- tibble(
  x = c(1, 2.6, 2.6, 2.6, 2.6, 2.6, 2.6, 4.25),
  y = c(3.5, 6, 5, 4, 3, 2, 1, 3.5),
  lab = c("制度与人口环境\n“类型”定位·职普协调\n财政投入·学龄人口周期",
          "教育目的：终结性就业→发展性、贯通性", "课程：专业设置对接工作过程",
          "教学：工学结合、情境中学习", "教师：在学校与企业之间“跨界”",
          "学生：学习投入与留存", "评价：能力可见、证书可携带",
          "教育结果\n结构：职普比、培养重心\n出口：升学通道、起薪回报"),
  w = c(1.25, 1.55, 1.55, 1.55, 1.55, 1.55, 1.55, 1.25), h = c(1.6, .7, .7, .7, .7, .7, .7, 1.6))
f1 <- ggplot() +
  geom_rect(data = box, aes(xmin = x - w / 2, xmax = x + w / 2, ymin = y - h / 2, ymax = y + h / 2),
            fill = c(G[["xl"]], rep("white", 6), G[["xl"]]), colour = "black", linewidth = 0.3) +
  geom_text(data = box, aes(x, y, label = lab), family = JF, size = 2.5, lineheight = 1.05) +
  annotate("segment", x = 1.63, xend = 1.81, y = 3.5, yend = 3.5, arrow = arrow(length = unit(1.5, "mm")), linewidth = .3) +
  annotate("segment", x = 3.39, xend = 3.61, y = 3.5, yend = 3.5, arrow = arrow(length = unit(1.5, "mm")), linewidth = .3) +
  annotate("text", x = 2.6, y = 6.65, label = "类型教育的教育学要素", family = JF, size = 2.7, fontface = "bold") +
  annotate("segment", x = 4.25, xend = 1, y = .3, yend = .3, linewidth = .3, linetype = "22") +
  annotate("segment", x = 1, xend = 1, y = .3, yend = 2.68, linewidth = .3, linetype = "22", arrow = arrow(length = unit(1.5, "mm"))) +
  annotate("segment", x = 4.25, xend = 4.25, y = 2.68, yend = .3, linewidth = .3, linetype = "22") +
  annotate("text", x = 2.6, y = .12, label = "反馈：出口回报影响家庭选择与地方招生（虚线）", family = JF, size = 2.3) +
  coord_cartesian(xlim = c(.3, 4.95), ylim = c(-.05, 6.9), expand = FALSE) + theme_void(base_family = JF)
save_j(f1, "图1_分析框架", 160, 95)

# ---------------- 图2 结构变化：职普比断点与 LMDI ----------------
seg_fit <- function(y) ifelse(y <= 2014.61, 0.4717 - 0.017065 * (y - 2012),
                       ifelse(y <= 2021.78, 0.4717 - 0.017065 * 2.61 - 0.0012853 * (y - 2014.61),
                              0.4717 - 0.017065 * 2.61 - 0.0012853 * 7.17 - 0.026725 * (y - 2021.78)))
d2 <- N |> filter(year >= 2012) |> select(year, `中职（含技工学校）` = share_sv_incl, `中职（教育部口径）` = share_sv_moe) |> pivot_longer(-year)
fit <- tibble(year = seq(2012, 2025, .05)) |> mutate(v = seg_fit(year))
f2a <- ggplot(d2, aes(year, value)) +
  annotate("rect", xmin = 2021.23, xmax = 2022.33, ymin = -Inf, ymax = Inf, fill = G[["xl"]]) +
  annotate("rect", xmin = 2013.54, xmax = 2015.68, ymin = -Inf, ymax = Inf, fill = G[["xl"]]) +
  geom_line(data = fit, aes(year, v), colour = G[["m"]], linewidth = .5) +
  geom_point(aes(shape = name), size = 1.6, fill = "white") +
  scale_shape_manual(values = c(16, 21)) +
  annotate("text", x = 2021.8, y = .49, label = "断点 2021.8", family = JF, size = 2.3) +
  annotate("text", x = 2014.6, y = .49, label = "断点 2014.6", family = JF, size = 2.3) +
  scale_y_continuous(labels = function(x) paste0(x * 100, "%"), limits = c(.24, .5)) + scale_x_continuous(breaks = seq(2012, 2025, 2)) +
  labs(x = NULL, y = "中职占高中阶段招生比例", tag = "（a）", title = "职普招生结构与分段回归") + theme_j() + theme(legend.position = c(.32, .15))
d2b <- LP |> select(period, `学龄人口效应` = cohort, `分流率效应` = rate, `净变化` = net) |> pivot_longer(-period) |>
  mutate(name = factor(name, levels = c("学龄人口效应", "分流率效应", "净变化")))
f2b <- ggplot(d2b, aes(period, value, fill = name)) +
  geom_hline(yintercept = 0, linewidth = .3) +
  geom_col(position = position_dodge(.8), width = .76, colour = "black", linewidth = .25) +
  geom_text(aes(label = sprintf("%+.0f", value), vjust = ifelse(value >= 0, -.4, 1.3)), position = position_dodge(.8), size = 2.1, family = JF) +
  scale_fill_manual(values = c(学龄人口效应 = "white", 分流率效应 = G[["l"]], 净变化 = G[["k"]])) +
  scale_y_continuous(limits = c(-215, 95)) +
  labs(x = NULL, y = "招生变化（万人）", tag = "（b）", title = "中职招生变化的 LMDI 分解") + theme_j() + theme(legend.position = c(.25, .88))
save_j(f2a | f2b, "图2_结构变化与分解", 160, 68)

# ---------------- 图3 制度锚定：方差分解与样本外预测 ----------------
VP <- read_csv("results/drivers_variance_partition.csv", show_col_types = FALSE)
OL <- c(y_vg = "职普比", y_hv = "高职规模", y_eq = "生均设备")
vp <- VP |> pivot_longer(-outcome) |> mutate(name = factor(name, levels = rev(c("省份固定效应（独有）", "共享部分", "经济—人口协变量（独有）", "年份", "残差"))),
                                             out = factor(OL[outcome], levels = rev(OL)))
f3a <- ggplot(vp, aes(value, out, fill = name)) +
  geom_col(width = .6, colour = "black", linewidth = .25) +
  geom_text(aes(label = ifelse(value > .07, paste0(round(value * 100), "%"), "")), position = position_stack(vjust = .5), size = 2.3, family = JF,
            colour = ifelse(vp$name %in% c("省份固定效应（独有）"), "white", "black")) +
  scale_fill_manual(values = c("省份固定效应（独有）" = G[["k"]], "共享部分" = G[["m"]], "经济—人口协变量（独有）" = "white", "年份" = G[["l"]], "残差" = G[["xl"]]),
                    breaks = c("省份固定效应（独有）", "共享部分", "经济—人口协变量（独有）", "年份", "残差")) +
  scale_x_continuous(labels = function(x) paste0(x * 100, "%"), expand = c(0, 0)) +
  labs(x = "方差解释比例", y = NULL, tag = "（a）", title = "方差分解") + theme_j() + theme(legend.position = "bottom") +
  guides(fill = guide_legend(nrow = 2))
CV <- read_csv("results/robustness_cv.csv", show_col_types = FALSE) |>
  pivot_longer(-outcome) |> mutate(out = factor(OL[outcome], levels = OL), name = ifelse(name == "random10", "随机 10 折交叉验证", "留一省交叉验证"))
f3b <- ggplot(CV, aes(out, value, fill = name)) +
  geom_hline(yintercept = 0, linewidth = .3) +
  geom_col(position = position_dodge(.72), width = .66, colour = "black", linewidth = .25) +
  geom_text(aes(label = sprintf("%.2f", value), vjust = ifelse(value >= 0, -.4, 1.3)), position = position_dodge(.72), size = 2.3, family = JF) +
  scale_fill_manual(values = c("随机 10 折交叉验证" = "white", "留一省交叉验证" = G[["m"]])) +
  scale_y_continuous(limits = c(-.35, 1)) +
  labs(x = NULL, y = "预测 R²", tag = "（b）", title = "随机森林样本外预测") + theme_j() + theme(legend.position = "bottom")
save_j(f3a | f3b, "图3_制度锚定", 160, 72)

# ---------------- 图4 教学过程 ----------------
Q <- read_csv("results/quality_national.csv", show_col_types = FALSE)
A <- read_csv("results/apprenticeship.csv", show_col_types = FALSE)
q4 <- Q |> select(year, `毕业生获证率` = cert, `一→二年级巩固率` = ret12) |> pivot_longer(-year) |> filter(!is.na(value))
f4a <- ggplot(q4, aes(year, value, linetype = name, shape = name)) +
  annotate("rect", xmin = 2020.5, xmax = 2024.3, ymin = -Inf, ymax = Inf, fill = G[["xl"]]) +
  geom_line(linewidth = .5) + geom_point(size = 1.5, fill = "white") +
  scale_shape_manual(values = c(16, 21)) + scale_linetype_manual(values = c("solid", "22")) +
  annotate("text", x = 2022.4, y = .47, label = "证书统计口径调整后", family = JF, size = 2.2) +
  scale_y_continuous(labels = function(x) paste0(x * 100, "%"), limits = c(.45, 1)) + scale_x_continuous(breaks = 2017:2024) +
  labs(x = NULL, y = "比例", tag = "（a）", title = "获证率与年级巩固率") + theme_j() + theme(legend.position = c(.27, .14))
M <- read_csv("data/national_moe_tables_2017_2024.csv", show_col_types = FALSE)
tq <- M |> filter(year %in% c(2017, 2024)) |> transmute(year = factor(year), `副高及以上职称` = tq_senior / tq_total, `未定职级` = tq_untitled / tq_total,
  `研究生学历` = tq_postgrad / tq_total) |> pivot_longer(-year)
f4b <- ggplot(tq, aes(name, value, fill = year)) +
  geom_col(position = position_dodge(.72), width = .66, colour = "black", linewidth = .25) +
  geom_text(aes(label = sprintf("%.1f%%", value * 100)), position = position_dodge(.72), vjust = -.4, size = 2.2, family = JF) +
  scale_fill_manual(values = c(`2017` = "white", `2024` = G[["m"]])) + scale_y_continuous(labels = function(x) paste0(x * 100, "%"), limits = c(0, .3)) +
  labs(x = NULL, y = "占专任教师比例", tag = "（b）", title = "中职专任教师结构") + theme_j() + theme(legend.position = c(.85, .85))
an <- A |> filter(region %in% c("总计", "河南")) |> mutate(region = ifelse(region == "总计", "全国", "河南"))
f4c <- ggplot(an, aes(year, share, linetype = region, shape = region)) + geom_line(linewidth = .5) + geom_point(size = 1.6, fill = "white") +
  scale_shape_manual(values = c(16, 21)) + scale_linetype_manual(values = c("solid", "22")) +
  scale_y_continuous(labels = function(x) paste0(x * 100, "%"), limits = c(0, .025)) +
  labs(x = NULL, y = "现代学徒制在校生占比", tag = "（c）", title = "现代学徒制覆盖率") + theme_j() + theme(legend.position = c(.25, .2))
D24 <- read_csv("results/quality_dual_deficit_2024.csv", show_col_types = FALSE)
f4d <- ggplot(D24, aes(equip, st)) +
  geom_vline(xintercept = median(D24$equip), linetype = "22", linewidth = .3) + geom_hline(yintercept = median(D24$st), linetype = "22", linewidth = .3) +
  geom_point(aes(size = students, fill = quad == "双短板"), shape = 21, colour = "black", stroke = .3) +
  ggrepel::geom_text_repel(data = D24 |> filter(region %in% c("河南", "贵州", "青海", "北京", "上海", "吉林", "浙江", "云南")), aes(label = region),
                           family = JF, size = 2.2, segment.size = .2, seed = 3, box.padding = .45, min.segment.length = 0, max.overlaps = 50) +
  scale_fill_manual(values = c(`TRUE` = G[["m"]], `FALSE` = "white"), labels = c(`TRUE` = "双短板省份", `FALSE` = "其他省份")) +
  scale_size_area(max_size = 5, guide = "none") + scale_x_log10(breaks = c(3, 5, 10, 20, 50)) +
  labs(x = "生均教学仪器设备值（千元，对数轴）", y = "生师比", tag = "（d）", title = "办学条件“双短板”（2024）") + theme_j() + theme(legend.position = c(.8, .85))
save_j((f4a | f4b) / (f4c | f4d), "图4_教学过程", 160, 130)

# ---------------- 图5 出口与人口约束 ----------------
PR <- read_csv("results/outcomes_progression.csv", show_col_types = FALSE)
VU <- read_csv("results/outcomes_vu_share.csv", show_col_types = FALSE)
pe <- bind_rows(PR |> transmute(year, v = zsb_rate, s = "专升本招生/当年高职毕业生"), VU |> transmute(year, v = vu_share, s = "职业本科/高等职业教育招生"))
f5a <- ggplot(pe, aes(year, v, linetype = s, shape = s)) +
  geom_hline(yintercept = .10, linewidth = .3, colour = G[["m"]]) +
  annotate("text", x = 2021.6, y = .113, label = "职业本科目标 10%", family = JF, size = 2.2, hjust = 0, colour = G[["k"]]) +
  geom_line(linewidth = .5) + geom_point(size = 1.6, fill = "white") +
  scale_shape_manual(values = c(16, 21)) + scale_linetype_manual(values = c("solid", "22")) +
  scale_y_continuous(labels = function(x) paste0(x * 100, "%"), limits = c(0, .2)) +
  scale_x_continuous(breaks = seq(2019, 2025, 2)) +
  labs(x = NULL, y = "比例", tag = "（a）", title = "升学通道") + theme_j() + theme(legend.position = "bottom", legend.direction = "vertical")
W <- read_csv("data/raw_manual/outcomes_progression_wages.csv", show_col_types = FALSE) |>
  filter(indicator %in% c("hv_start_wage", "ug_start_wage", "migrant_monthly_income")) |>
  mutate(s = c(hv_start_wage = "高职毕业生半年后月收入", ug_start_wage = "本科毕业生半年后月收入", migrant_monthly_income = "农民工月均收入")[indicator])
f5b <- ggplot(W, aes(year, value, linetype = s, shape = s)) + geom_line(linewidth = .5) + geom_point(size = 1.6, fill = "white") +
  scale_shape_manual(values = c(本科毕业生半年后月收入 = 17, 高职毕业生半年后月收入 = 16, 农民工月均收入 = 21)) +
  scale_linetype_manual(values = c(本科毕业生半年后月收入 = "dotted", 高职毕业生半年后月收入 = "solid", 农民工月均收入 = "22")) +
  scale_y_continuous(limits = c(2500, 6500)) + scale_x_continuous(breaks = seq(2012, 2024, 4)) +
  labs(x = NULL, y = "元/月（名义值）", tag = "（b）", title = "起薪回报") + theme_j() + theme(legend.position = "bottom", legend.direction = "vertical")
HP <- read_csv("results/henan_projection.csv", show_col_types = FALSE)
nidx <- bind_rows(N |> filter(year >= 2017) |> transmute(year, jg = junior_grad), read_csv("results/projection_secondary_voc.csv", show_col_types = FALSE) |> distinct(year, junior) |> transmute(year, jg = junior)) |>
  filter(year <= 2040) |> mutate(idx = jg / N$junior_grad[N$year == 2025], who = "全国")
d5c <- bind_rows(nidx |> select(year, idx, who), HP |> transmute(year, idx, who = "河南"))
f5c <- ggplot(d5c, aes(year, idx, linetype = who)) +
  annotate("rect", xmin = 2025.5, xmax = 2040.5, ymin = -Inf, ymax = Inf, fill = G[["xl"]]) +
  geom_hline(yintercept = 1, linewidth = .3, linetype = "dotted") + geom_line(linewidth = .55) +
  scale_linetype_manual(values = c(全国 = "22", 河南 = "solid")) +
  scale_x_continuous(breaks = c(2020, 2030, 2040)) + scale_y_continuous(limits = c(.2, 1.25)) +
  labs(x = NULL, y = "初中毕业生指数（2025 年 = 1）", tag = "（c）", title = "学龄人口约束") + theme_j() + theme(legend.position = "bottom", legend.direction = "vertical")
save_j(f5a | f5b | f5c, "图5_出口与人口约束", 160, 78)
