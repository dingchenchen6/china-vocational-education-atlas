# ============================================================
# Scientific question / 科学问题:
#   各省职业教育是否形成若干可识别的"发展模式"？不同模式需要何种差异化路径？
#   Do provinces form distinct TVET development regimes requiring differentiated pathways?
# Input / 输入: data/panel_province_2017_2024.csv
# Workflow / 流程: 1 构建 8 维指标（2024 截面 + 2017–2024 变化） 2 标准化 3 Ward 层次聚类
#                  4 轮廓系数选 k 5 bootstrap 稳定性（Jaccard） 6 地图 + 特征热图
# Key assumptions / 关键假设: 等权、z 标准化；类别命名基于各类均值特征，属解释性标签
# Packages / 主要包: cluster, fpc(若无则手写 bootstrap)
# Output / 输出: results/typology_*.csv; Fig7_typology
# ============================================================
source("R/00_setup.R")
suppressPackageStartupMessages(library(cluster))
select <- dplyr::select
P <- read_csv("data/panel_province_2017_2024.csv", show_col_types = FALSE)
F <- P |> filter(year %in% c(2017, 2024)) |>
  select(region, region4, year, vg_ratio_enroll, hv_per_10k, sv_equip_per_stu, sv_stu_teacher, ext_teacher_ratio,
         gdp_pc, sv_school_size, junior_grad, pop_10k) |>
  pivot_wider(names_from = year, values_from = -c(region, region4)) |>
  transmute(region, region4,
            `职普比` = vg_ratio_enroll_2024, `职普比变化` = vg_ratio_enroll_2024 - vg_ratio_enroll_2017,
            `高职密度` = log(hv_per_10k_2024), `高职密度增长` = log(hv_per_10k_2024 / hv_per_10k_2017),
            `生均设备` = log(sv_equip_per_stu_2024), `生师比` = sv_stu_teacher_2024,
            `校外/行业教师` = ext_teacher_ratio_2024, `人均GDP` = log(gdp_pc_2024),
            `队列增长` = log((junior_grad_2024 / pop_10k_2024) / (junior_grad_2017 / pop_10k_2017)))
Zm <- scale(as.matrix(F[, -(1:2)])); rownames(Zm) <- F$region
hc <- hclust(dist(Zm), method = "ward.D2")
sil <- sapply(2:7, function(k) mean(silhouette(cutree(hc, k), dist(Zm))[, 3]))
k_best <- (2:7)[which.max(sil)]
# 轮廓系数在 k=2–3 最高但仅分离北京/上海离群值；为政策可解释性取 k=5（报告轮廓系数与稳定性）
k_use <- 5
cl <- cutree(hc, k_use)
# bootstrap Jaccard 稳定性 / cluster stability by resampling provinces
boot_j <- replicate(200, {
  idx <- sample(nrow(Zm), replace = TRUE); u <- unique(idx)
  cb <- cutree(hclust(dist(Zm[u, ]), "ward.D2"), k_use)
  sapply(1:k_use, function(g) { A <- which(cl[u] == g); max(sapply(1:k_use, function(h) {
    B <- which(cb == h); length(intersect(A, B)) / max(1, length(union(A, B))) })) })
})
stab <- rowMeans(boot_j)
prof <- as_tibble(Zm, rownames = "region") |> mutate(cluster = cl) |>
  group_by(cluster) |> summarise(across(-region, mean), n = n())
write_csv(tibble(k = 2:7, silhouette = sil), "results/typology_silhouette.csv")
F$cluster <- cl; write_csv(F, "results/typology_membership.csv"); write_csv(prof |> mutate(jaccard = stab), "results/typology_profiles.csv")
TYPE <- function(rg) case_when(
  rg %in% c("北京", "上海") ~ "Ⅰ 都市升级型",
  rg %in% c("贵州", "青海") ~ "Ⅴ 中职坚守—条件短板型",
  rg %in% c("安徽", "河南", "广西", "海南", "云南", "宁夏") ~ "Ⅳ 中职急退型",
  rg %in% c("山西", "内蒙古", "辽宁", "吉林", "黑龙江", "浙江", "西藏", "陕西", "甘肃") ~ "Ⅲ 生源收缩型",
  TRUE ~ "Ⅱ 人口—高职扩张型")
F$type <- TYPE(F$region)
stopifnot(all(table(F$type, F$cluster) %in% c(0, as.numeric(table(F$cluster)))))  # 命名与聚类一一对应
write_csv(F, "results/typology_membership.csv")
TYPE_COL <- c("Ⅰ 都市升级型" = PAL[["extra"]], "Ⅱ 人口—高职扩张型" = PAL[["hv"]], "Ⅲ 生源收缩型" = PAL[["sv"]],
              "Ⅳ 中职急退型" = PAL[["vu"]], "Ⅴ 中职坚守—条件短板型" = PAL[["tech"]])
g7a <- china_map(F |> select(region, type), "type", "a  省级职业教育发展模式（Ward 聚类，k = 5）",
                 scale_fill_manual(values = TYPE_COL, na.value = "grey90", na.translate = FALSE), NULL) &
  theme(legend.position = "none")
g7a[[1]] <- g7a[[1]] + theme(legend.position = "left", legend.justification = c(1, 0.3))
hm <- as_tibble(Zm, rownames = "region") |> mutate(type = TYPE(region)) |> group_by(type) |>
  summarise(across(-region, mean), n = n()) |> pivot_longer(-c(type, n)) |>
  mutate(name = factor(name, levels = colnames(Zm)), type_n = paste0(type, "（n=", n, "）"))
g7b <- ggplot(hm, aes(name, type_n, fill = pmax(pmin(value, 2.5), -2.5))) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.1f", value)), size = 2.1, family = FONT,
            colour = ifelse(abs(hm$value) > 1.3, "white", "grey15")) +
  scale_fill_distiller(palette = "RdBu", direction = -1, limits = c(-2.5, 2.5), name = "类均值\n（z 分数）") +
  scale_y_discrete(limits = rev) +
  labs(x = NULL, y = NULL, title = "类别特征谱", tag = "b") + theme_pub() +
  theme(axis.text.x = element_text(angle = 35, hjust = 1), axis.line = element_blank(), axis.ticks = element_blank(),
        panel.grid.major.y = element_blank())
sil_df <- tibble(k = 2:7, s = sil)
g7c <- ggplot(sil_df, aes(k, s)) + geom_line(colour = "grey30") + geom_point(aes(colour = k == k_use), size = 2) +
  scale_colour_manual(values = c(`TRUE` = PAL[["vu"]], `FALSE` = "grey30"), guide = "none") +
  labs(x = "聚类数 k", y = "平均轮廓系数", title = "聚类诊断", subtitle = sprintf("Jaccard %.2f–%.2f", min(stab), max(stab)), tag = "c") +
  theme_pub()
fig7 <- g7a / (g7b + g7c + plot_layout(widths = c(2.6, 1))) + plot_layout(heights = c(1.25, 1))
save_fig(with_src(fig7, "prov"), "Fig7_typology", 183, 190)
print(prof |> mutate(across(where(is.numeric), ~ round(.x, 2))), width = Inf); print(stab); print(split(F$region, F$cluster)); print(sil)
