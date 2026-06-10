# =============================================================
# LCA结果后处理：不重新跑LCA，只统一命名并导出论文版结果
# =============================================================
# 运行前提：
# 你的 out_path 文件夹中已经有：
#   LCA版_核心功能使用者LCA分类数据.csv
#   LCA版_最终分组用户数据.csv
#   LCA版_结果2_LCA模型拟合指标.xlsx
# =============================================================

required_pkgs <- c("tidyverse", "readxl", "openxlsx", "ggplot2", "gtsummary", "flextable")
for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}

# =============================================================
# 1. 路径设置
# =============================================================

data_path <- "/Users/starry/Desktop/健康云数据/"
out_path  <- data_path

old_name <- "健康记录管理型"
new_name <- "主动健康管理型"   # 如需贴近老师原话，也可改成“活跃健康管理型”

safe_prop <- function(x) round(mean(x, na.rm = TRUE) * 100, 2)

rename_lca_class <- function(x) {
  x <- as.character(x)
  x[x == old_name] <- new_name
  x
}

# =============================================================
# 2. 读取已经跑好的LCA结果
# =============================================================

user_function_users <- readr::read_csv(
  paste0(out_path, "LCA版_核心功能使用者LCA分类数据.csv"),
  show_col_types = FALSE,
  locale = readr::locale(encoding = "UTF-8")
)

user_final_lca <- readr::read_csv(
  paste0(out_path, "LCA版_最终分组用户数据.csv"),
  show_col_types = FALSE,
  locale = readr::locale(encoding = "UTF-8")
)

lca_fit_stats <- readxl::read_excel(
  paste0(out_path, "LCA版_结果2_LCA模型拟合指标.xlsx")
)

cat("✅ 已读取既有LCA结果。\n")
cat("核心功能使用者人数：", nrow(user_function_users), "\n")
cat("最终分组数据人数：", nrow(user_final_lca), "\n")

# =============================================================
# 3. 统一类别命名
# =============================================================

user_function_users <- user_function_users %>%
  dplyr::mutate(
    lca_class = rename_lca_class(lca_class),
    lca_class = factor(
      lca_class,
      levels = c(new_name, "预约服务主导型", "医疗服务利用型", "风险评估偏好型")
    )
  )

user_final_lca <- user_final_lca %>%
  dplyr::mutate(
    final_group = rename_lca_class(final_group),
    final_group = factor(
      final_group,
      levels = c("注册未使用者", new_name, "预约服务主导型", "医疗服务利用型", "风险评估偏好型")
    )
  )

cat("✅ 已完成类别改名：", old_name, " → ", new_name, "\n")

# =============================================================
# 4. 论文版表1：LCA模型拟合指标
# =============================================================

lca_fit_stats_out <- lca_fit_stats %>%
  dplyr::mutate(
    是否推荐 = ifelse(BIC == min(BIC, na.rm = TRUE), "BIC最低，推荐", "")
  )

openxlsx::write.xlsx(
  lca_fit_stats_out,
  paste0(out_path, "论文版_表1_LCA模型拟合指标.xlsx"),
  overwrite = TRUE
)

readr::write_csv(
  lca_fit_stats_out,
  paste0(out_path, "论文版_表1_LCA模型拟合指标.csv")
)

# =============================================================
# 5. 论文版表2：四类潜在画像特征
# =============================================================

lca_profile_paper <- user_function_users %>%
  dplyr::group_by(lca_class) %>%
  dplyr::summarise(
    N = dplyr::n(),
    占核心功能使用者比例 = round(dplyr::n() / nrow(user_function_users) * 100, 2),

    风险评估使用率 = safe_prop(has_module_risk == 1),
    健康记录使用率 = safe_prop(has_module_health_record == 1),
    预约服务使用率 = safe_prop(has_module_appointment == 1),
    医疗服务使用率 = safe_prop(has_module_medical == 1),
    科普服务使用率 = safe_prop(has_module_science == 1),

    风险评估次数_中位数 = median(module_risk, na.rm = TRUE),
    健康记录次数_中位数 = median(module_health_record, na.rm = TRUE),
    预约服务次数_中位数 = median(module_appointment, na.rm = TRUE),
    医疗服务次数_中位数 = median(module_medical, na.rm = TRUE),
    科普服务次数_中位数 = median(module_science, na.rm = TRUE),

    `5大功能板块多样性_中位数` = median(module_diversity_5, na.rm = TRUE),
    `5大功能板块总使用次数_中位数` = median(module_total_cnt_5, na.rm = TRUE),
    后验概率_中位数 = median(lca_max_posterior, na.rm = TRUE),

    登录记录率 = safe_prop(has_login == 1),
    登录次数_中位数 = median(login_cnt, na.rm = TRUE),
    评价反馈参与率 = safe_prop(has_feedback == 1),
    评价反馈次数_中位数 = median(feedback_cnt, na.rm = TRUE),
    .groups = "drop"
  )

openxlsx::write.xlsx(
  lca_profile_paper,
  paste0(out_path, "论文版_表2_LCA四类潜在画像特征.xlsx"),
  overwrite = TRUE
)

readr::write_csv(
  lca_profile_paper,
  paste0(out_path, "论文版_表2_LCA四类潜在画像特征.csv")
)

# =============================================================
# 6. 论文版表3：最终人群画像概览
# =============================================================

final_group_profile_paper <- user_final_lca %>%
  dplyr::group_by(final_group) %>%
  dplyr::summarise(
    N = dplyr::n(),
    占全部人口学完整用户比例 = round(dplyr::n() / nrow(user_final_lca) * 100, 2),

    风险评估使用率 = safe_prop(has_module_risk == 1),
    健康记录使用率 = safe_prop(has_module_health_record == 1),
    预约服务使用率 = safe_prop(has_module_appointment == 1),
    医疗服务使用率 = safe_prop(has_module_medical == 1),
    科普服务使用率 = safe_prop(has_module_science == 1),

    `5大功能板块多样性_中位数` = median(module_diversity_5, na.rm = TRUE),
    登录记录率 = safe_prop(has_login == 1),
    评价反馈参与率 = safe_prop(has_feedback == 1),
    .groups = "drop"
  )

openxlsx::write.xlsx(
  final_group_profile_paper,
  paste0(out_path, "论文版_表3_最终人群画像概览.xlsx"),
  overwrite = TRUE
)

readr::write_csv(
  final_group_profile_paper,
  paste0(out_path, "论文版_表3_最终人群画像概览.csv")
)

# =============================================================
# 7. 论文版图1：四类画像功能板块使用热力图
# =============================================================

heatmap_data <- user_function_users %>%
  dplyr::group_by(lca_class) %>%
  dplyr::summarise(
    健康记录 = safe_prop(has_module_health_record == 1),
    医疗服务 = safe_prop(has_module_medical == 1),
    科普服务 = safe_prop(has_module_science == 1),
    预约服务 = safe_prop(has_module_appointment == 1),
    风险评估 = safe_prop(has_module_risk == 1),
    .groups = "drop"
  ) %>%
  tidyr::pivot_longer(
    cols = c("健康记录", "医疗服务", "科普服务", "预约服务", "风险评估"),
    names_to = "功能板块",
    values_to = "使用率"
  ) %>%
  dplyr::mutate(
    lca_class = factor(
      lca_class,
      levels = c(new_name, "医疗服务利用型", "预约服务主导型", "风险评估偏好型")
    ),
    功能板块 = factor(
      功能板块,
      levels = c("健康记录", "医疗服务", "科普服务", "预约服务", "风险评估")
    )
  )

p_heatmap_paper <- ggplot(
  heatmap_data,
  aes(x = 功能板块, y = lca_class, fill = 使用率)
) +
  geom_tile(color = "white", linewidth = 0.7) +
  geom_text(aes(label = paste0(使用率, "%")), size = 4) +
  scale_fill_gradient(
    low = "#F7FBFF",
    high = "#2171B5",
    name = "使用率（%）"
  ) +
  labs(
    title = "核心功能使用者不同潜在类别的功能板块使用特征",
    x = "功能板块",
    y = "潜在类别"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 30, hjust = 1),
    panel.grid = element_blank()
  )

ggsave(
  paste0(out_path, "论文版_图1_LCA四类画像功能板块使用热力图.png"),
  p_heatmap_paper,
  dpi = 300,
  width = 8,
  height = 5
)

# =============================================================
# 8. 论文版表4：四类潜在类别行为特征比较
# =============================================================

table_lca_behavior_paper <- user_function_users %>%
  dplyr::mutate(
    lca_class = factor(
      lca_class,
      levels = c(new_name, "预约服务主导型", "医疗服务利用型", "风险评估偏好型")
    ),
    has_login = factor(has_login, levels = c(0, 1), labels = c("无登录记录", "有登录记录")),
    has_feedback = factor(has_feedback, levels = c(0, 1), labels = c("未参与评价", "参与评价")),
    has_reading = factor(has_reading, levels = c(0, 1), labels = c("无科普阅读", "有科普阅读")),
    stickiness_level = factor(stickiness_level)
  ) %>%
  dplyr::select(
    lca_class,
    module_diversity_5,
    module_total_cnt_5,
    func_diversity,
    has_login,
    login_cnt,
    login_active_days,
    login_span_days,
    login_stickiness,
    stickiness_level,
    has_reading,
    reading_cnt,
    has_feedback,
    feedback_cnt,
    lca_max_posterior
  ) %>%
  gtsummary::tbl_summary(
    by = lca_class,
    statistic = list(
      gtsummary::all_continuous() ~ "{median} ({p25}, {p75})",
      gtsummary::all_categorical() ~ "{n} ({p}%)"
    ),
    label = list(
      module_diversity_5 ~ "5大功能板块多样性得分",
      module_total_cnt_5 ~ "5大功能板块总使用次数",
      func_diversity ~ "具体功能多样性得分",
      has_login ~ "是否有登录记录",
      login_cnt ~ "登录次数",
      login_active_days ~ "登录活跃天数",
      login_span_days ~ "登录跨度天数",
      login_stickiness ~ "登录粘性得分",
      stickiness_level ~ "粘性分层",
      has_reading ~ "是否有科普阅读",
      reading_cnt ~ "科普阅读次数",
      has_feedback ~ "是否参与满意度评价",
      feedback_cnt ~ "满意度评价次数",
      lca_max_posterior ~ "最大后验概率"
    ),
    missing = "no"
  ) %>%
  gtsummary::add_p(
    test = list(
      gtsummary::all_continuous() ~ "kruskal.test",
      gtsummary::all_categorical() ~ "chisq.test"
    )
  ) %>%
  gtsummary::bold_p(t = 0.05) %>%
  gtsummary::bold_labels() %>%
  gtsummary::modify_caption("**表4 核心功能使用者不同潜在类别的行为特征比较**")

table_lca_behavior_paper %>%
  gtsummary::as_flex_table() %>%
  flextable::save_as_docx(
    path = paste0(out_path, "论文版_表4_LCA四类潜在类别行为特征比较.docx")
  )

# =============================================================
# 9. 保存改名后的个体数据
# =============================================================

readr::write_csv(
  user_function_users,
  paste0(out_path, "论文版_核心功能使用者LCA分类数据_改名后.csv")
)

readr::write_csv(
  user_final_lca,
  paste0(out_path, "论文版_最终分组用户数据_改名后.csv")
)

# =============================================================
# 10. 完成提示
# =============================================================

cat("\n✅ LCA后处理完成！没有重新跑LCA模型。\n")
cat("类别命名已统一：", old_name, " → ", new_name, "\n")
cat("\n已生成论文版文件：\n")
cat("1）论文版_表1_LCA模型拟合指标.xlsx\n")
cat("2）论文版_表2_LCA四类潜在画像特征.xlsx\n")
cat("3）论文版_表3_最终人群画像概览.xlsx\n")
cat("4）论文版_图1_LCA四类画像功能板块使用热力图.png\n")
cat("5）论文版_表4_LCA四类潜在类别行为特征比较.docx\n")
cat("6）论文版_核心功能使用者LCA分类数据_改名后.csv\n")
