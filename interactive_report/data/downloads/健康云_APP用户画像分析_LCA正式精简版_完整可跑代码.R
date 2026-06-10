# =============================================================
# 健康管理APP用户行为画像研究
# LCA正式精简版
#
# 使用建议：
# 1. 本版用于论文主分析。
# 2. 先比较“注册未使用者”与“核心功能使用者”。
# 3. 再在“核心功能使用者”中进行潜在类别分析（LCA）。
# 4. LCA只比较3类和4类模型：
#      - 这是基于快速版结果显示4类较优后的正式精简分析；
#      - 避免2-6类、nrep=20的完整模型运行过慢。
# 5. LCA设置：
#      - 候选类别数：3类、4类
#      - 随机起点：20次
#      - 最大迭代：3000次
# =============================================================

# =============================================================
# 健康管理APP用户行为画像研究
# 大功能板块聚类
# 分析框架：
# 结果1：数据清理后的基本情况
# 结果2：大功能板块使用情况描述
# 结果3：基于大功能板块的聚类画像
# 结果4：四类画像的大功能板块特征
# 结果5：四类画像人群比较
#        - 人口学特征
#        - 慢病情况
#        - 功能多样性
#        - 板块多样性
#        - 活跃度
#        - 粘性
#        - 阅读行为
#        - 评价反馈行为
# =============================================================

rm(list = ls())

# =============================================================
# 0. 加载包
# =============================================================

required_pkgs <- c(
  "tidyverse",
  "readxl",
  "lubridate",
  "gtsummary",
  "flextable",
  "factoextra",
  "cluster",
  "ggplot2",
  "openxlsx",
  "broom",
  "forcats"
)

for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}

set.seed(42)


# =============================================================
# LCA正式模型参数
# =============================================================
# 快速版已经提示4类较优，因此正式分析只比较3类和4类。
# 如果运行仍然太慢，可以先把 LCA_NREP 改为 10；
# 如果老师要求完整比较，可以把 LCA_K_CANDIDATES 改为 2:5 或 2:6。
LCA_K_CANDIDATES <- 3:4
LCA_NREP <- 20
LCA_MAXITER <- 3000


# =============================================================
# 1. 路径设置与数据读入
# =============================================================

data_path <- "/Users/starry/Desktop/健康云数据/"
out_path  <- data_path

safe_read_csv <- function(file, encoding = "UTF-8") {
  readr::read_csv(
    file,
    locale = readr::locale(encoding = encoding),
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE
  )
}

# 20250527批次
base_may    <- safe_read_csv(paste0(data_path, "20250527-基础信息.csv"))
reading_may <- safe_read_csv(paste0(data_path, "20250527_科普阅读.csv"))
push        <- safe_read_csv(paste0(data_path, "20250527_科普推送.csv"))

# 2025-11-14批次
appt       <- safe_read_csv(paste0(data_path, "2025-11-14_df_appointment_part.csv"))
assessment <- safe_read_csv(paste0(data_path, "2025-11-14_df_assessment_part.csv"))
familydoc  <- safe_read_csv(paste0(data_path, "2025-11-14_df_familydoctor_part.csv"))
drug       <- safe_read_csv(paste0(data_path, "2025-11-14_df_internet_drug_part.csv"))
hospital   <- safe_read_csv(paste0(data_path, "2025-11-14_df_internet_hospital_part.csv"))
reg_info   <- safe_read_csv(paste0(data_path, "2025-11-14_df_reg_time.csv"))
vaccine    <- safe_read_csv(paste0(data_path, "2025-11-14_df_vaccine_part.csv"))

# 2025-12-26批次
bp_bg    <- safe_read_csv(paste0(data_path, "2025-12-26_df_iot_part_bp.csv"))
id_match <- safe_read_csv(paste0(data_path, "2025-12-26_fdu_user_id_card_match.csv"))

# 慢病匹配
chronic <- readxl::read_excel(paste0(data_path, "慢病匹配.xlsx"))

# 登录数据
login_raw <- safe_read_csv(paste0(data_path, "login_date.csv"))

# 满意度评价数据
evaluation <- safe_read_csv(paste0(data_path, "evaluation.csv"))

cat("=== 各表读入行数 ===\n")
cat("base_may:", nrow(base_may), "\n")
cat("reading_may:", nrow(reading_may), "\n")
cat("push:", nrow(push), "\n")
cat("assessment:", nrow(assessment), "\n")
cat("familydoc:", nrow(familydoc), "\n")
cat("drug:", nrow(drug), "\n")
cat("hospital:", nrow(hospital), "\n")
cat("appt:", nrow(appt), "\n")
cat("vaccine:", nrow(vaccine), "\n")
cat("bp_bg:", nrow(bp_bg), "\n")
cat("login_raw:", nrow(login_raw), "×", ncol(login_raw), "\n")
cat("evaluation:", nrow(evaluation), "×", ncol(evaluation), "\n")
cat("id_match:", nrow(id_match), "\n")
cat("chronic:", nrow(chronic), "\n")


# =============================================================
# 2. 通用函数
# =============================================================

clean_id <- function(x) {
  x <- as.character(x)
  x <- stringr::str_trim(x)
  x <- stringr::str_replace_all(x, "\\s+", "")
  x <- stringr::str_replace_all(x, "　", "")
  x <- toupper(x)
  x[x %in% c("", "NA", "NAN", "NULL", "UNKNOWN", "未知")] <- NA_character_
  x
}

clean_gender <- function(x) {
  x <- as.character(x)
  x <- stringr::str_trim(x)
  x[x %in% c("", "NA", "Unknown", "unknown", "UNKNOWN", "未知")] <- NA_character_
  
  dplyr::case_when(
    x %in% c("1", "男", "男性", "M", "m", "male", "Male") ~ "男",
    x %in% c("2", "女", "女性", "F", "f", "female", "Female") ~ "女",
    TRUE ~ x
  )
}

parse_date_flexible <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXct") || inherits(x, "POSIXlt")) return(as.Date(x))
  
  if (is.numeric(x)) {
    return(suppressWarnings(as.Date(x, origin = "1899-12-30")))
  }
  
  x_chr <- as.character(x)
  x_chr <- stringr::str_trim(x_chr)
  x_chr[x_chr %in% c("", "NA", "NaN", "NULL", "Unknown", "unknown", "未知")] <- NA_character_
  
  out <- suppressWarnings(lubridate::parse_date_time(
    x_chr,
    orders = c(
      "ymd HMS", "ymd HM", "ymd",
      "y/m/d HMS", "y/m/d HM", "y/m/d",
      "y-m-d HMS", "y-m-d HM", "y-m-d",
      "Ymd HMS", "Ymd HM", "Ymd",
      "mdy HMS", "mdy HM", "mdy"
    )
  ))
  
  as.Date(out)
}

find_first_col <- function(df, candidates) {
  out <- candidates[candidates %in% names(df)][1]
  if (is.na(out)) NA_character_ else out
}

safe_prop <- function(x) {
  round(mean(x, na.rm = TRUE) * 100, 2)
}


# =============================================================
# 3. ID统一与追加 idcard
# =============================================================

cat("\n=== id_match 原始列名 ===\n")
print(names(id_match))

id_match <- id_match %>%
  rename_with(~dplyr::case_when(
    . %in% c("id", "id_fudan") ~ "id_fudan",
    . %in% c("id_card", "idcard") ~ "idcard",
    TRUE ~ .
  ))

if (!all(c("id_fudan", "idcard") %in% names(id_match))) {
  stop("id_match 中未识别到 id_fudan 和 idcard，请检查列名。")
}

id_match <- id_match %>%
  dplyr::mutate(
    id_fudan = clean_id(id_fudan),
    idcard   = clean_id(idcard)
  ) %>%
  dplyr::filter(!is.na(id_fudan), !is.na(idcard)) %>%
  dplyr::distinct(id_fudan, .keep_all = TRUE)

id_match_clean <- id_match %>%
  dplyr::mutate(
    id_fudan_clean = clean_id(id_fudan),
    idcard_clean   = clean_id(idcard)
  ) %>%
  dplyr::filter(!is.na(id_fudan_clean), !is.na(idcard_clean)) %>%
  dplyr::distinct(id_fudan_clean, .keep_all = TRUE)

add_idcard <- function(df, df_name = "") {
  if ("idcard" %in% names(df)) {
    out <- df %>%
      dplyr::mutate(idcard = clean_id(idcard))
    
  } else if ("id_card" %in% names(df)) {
    out <- df %>%
      dplyr::rename(idcard = id_card) %>%
      dplyr::mutate(idcard = clean_id(idcard))
    
  } else if ("id_fudan" %in% names(df)) {
    out <- df %>%
      dplyr::mutate(id_fudan = clean_id(id_fudan)) %>%
      dplyr::left_join(id_match, by = "id_fudan") %>%
      dplyr::mutate(idcard = clean_id(idcard))
    
  } else if ("id" %in% names(df)) {
    out <- df %>%
      dplyr::rename(id_fudan = id) %>%
      dplyr::mutate(id_fudan = clean_id(id_fudan)) %>%
      dplyr::left_join(id_match, by = "id_fudan") %>%
      dplyr::mutate(idcard = clean_id(idcard))
    
  } else {
    stop(paste0(df_name, " 没有可识别的id列。当前列名：", paste(names(df), collapse = ",")))
  }
  
  out %>% dplyr::filter(!is.na(idcard))
}

assessment_id  <- add_idcard(assessment, "assessment")
familydoc_id   <- add_idcard(familydoc,  "familydoc")
drug_id        <- add_idcard(drug,       "drug")
hospital_id    <- add_idcard(hospital,   "hospital")
appt_id        <- add_idcard(appt,       "appt")
vaccine_id     <- add_idcard(vaccine,    "vaccine")
bp_bg_id       <- add_idcard(bp_bg,      "bp_bg")
reg_info_id    <- add_idcard(reg_info,   "reg_info")
base_may_id    <- add_idcard(base_may,   "base_may")
reading_may_id <- add_idcard(reading_may, "reading_may")
evaluation_id  <- add_idcard(evaluation, "evaluation")

cat("\n=== ID追加后行数 ===\n")
cat("base_may_id:", nrow(base_may_id), "\n")
cat("reading_may_id:", nrow(reading_may_id), "\n")
cat("assessment_id:", nrow(assessment_id), "\n")
cat("bp_bg_id:", nrow(bp_bg_id), "\n")
cat("evaluation_id:", nrow(evaluation_id), "\n")


# =============================================================
# 4. 构建各功能使用次数
# =============================================================

cnt_by_id <- function(df, col) {
  df %>%
    dplyr::filter(!is.na(idcard)) %>%
    dplyr::group_by(idcard) %>%
    dplyr::summarise(!!col := n(), .groups = "drop")
}

# 4.1 风险评估
assessment_time_col <- find_first_col(
  assessment_id,
  c("测量时间", "评估时间", "assessment_time", "assess_time", "create_time", "created_at", "时间", "日期")
)

assessment_id_col <- find_first_col(
  assessment_id,
  c("assessment_id", "assess_id", "eval_id", "evaluation_id", "评估ID", "评估id", "记录ID", "record_id")
)

if (!is.na(assessment_id_col)) {
  feat_assessment <- assessment_id %>%
    dplyr::filter(!is.na(idcard), !is.na(.data[[assessment_id_col]])) %>%
    dplyr::distinct(idcard, .data[[assessment_id_col]]) %>%
    dplyr::group_by(idcard) %>%
    dplyr::summarise(assessment_cnt = n(), .groups = "drop")
} else if (!is.na(assessment_time_col)) {
  feat_assessment <- assessment_id %>%
    dplyr::filter(!is.na(idcard), !is.na(.data[[assessment_time_col]])) %>%
    dplyr::distinct(idcard, .data[[assessment_time_col]]) %>%
    dplyr::group_by(idcard) %>%
    dplyr::summarise(assessment_cnt = n(), .groups = "drop")
} else {
  feat_assessment <- cnt_by_id(assessment_id, "assessment_cnt")
}

# 4.2 其他小功能
feat_familydoc <- cnt_by_id(familydoc_id, "familydoc_cnt")
feat_drug      <- cnt_by_id(drug_id,      "drug_cnt")
feat_hospital  <- cnt_by_id(hospital_id,  "hospital_cnt")
feat_appt      <- cnt_by_id(appt_id,      "appt_cnt")
feat_vaccine   <- cnt_by_id(vaccine_id,   "vaccine_cnt")

# 4.3 科普阅读
read_title_col <- find_first_col(
  reading_may_id,
  c("d.name", "阅读文章的标题", "文章标题", "标题", "title", "article_title", "content_title")
)

read_article_col <- find_first_col(
  reading_may_id,
  c("article_id", "content_id", "news_id", "文章ID", "文章id", "id_article")
)

if (!is.na(read_article_col)) {
  feat_reading <- reading_may_id %>%
    dplyr::filter(!is.na(idcard), !is.na(.data[[read_article_col]])) %>%
    dplyr::distinct(idcard, .data[[read_article_col]]) %>%
    dplyr::group_by(idcard) %>%
    dplyr::summarise(reading_cnt = n(), .groups = "drop")
} else if (!is.na(read_title_col)) {
  feat_reading <- reading_may_id %>%
    dplyr::filter(!is.na(idcard), !is.na(.data[[read_title_col]])) %>%
    dplyr::distinct(idcard, .data[[read_title_col]]) %>%
    dplyr::group_by(idcard) %>%
    dplyr::summarise(reading_cnt = n(), .groups = "drop")
} else {
  feat_reading <- cnt_by_id(reading_may_id, "reading_cnt")
}

# 4.4 血压血糖/健康记录
bp_date_col <- find_first_col(
  bp_bg_id,
  c("测量时间", "测量日期", "measure_date", "measurement_date", "create_time", "created_at", "record_time", "日期", "时间")
)

if (!is.na(bp_date_col)) {
  bp_freq <- bp_bg_id %>%
    dplyr::filter(!is.na(idcard)) %>%
    dplyr::mutate(bp_d = parse_date_flexible(.data[[bp_date_col]])) %>%
    dplyr::group_by(idcard) %>%
    dplyr::summarise(
      bp_bg_cnt = n(),
      bp_bg_active_days = n_distinct(bp_d, na.rm = TRUE),
      bp_bg_span_days = ifelse(
        all(is.na(bp_d)),
        NA_real_,
        as.numeric(max(bp_d, na.rm = TRUE) - min(bp_d, na.rm = TRUE) + 1)
      ),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      bp_bg_freq = ifelse(
        !is.na(bp_bg_span_days) & bp_bg_span_days > 0,
        bp_bg_cnt / bp_bg_span_days,
        bp_bg_cnt
      )
    )
} else {
  bp_freq <- bp_bg_id %>%
    dplyr::filter(!is.na(idcard)) %>%
    dplyr::group_by(idcard) %>%
    dplyr::summarise(
      bp_bg_cnt = n(),
      bp_bg_active_days = NA_real_,
      bp_bg_span_days = NA_real_,
      bp_bg_freq = n(),
      .groups = "drop"
    )
}

# 4.5 满意度评价/评价反馈
eval_id_col <- find_first_col(
  evaluation_id,
  c("evaluation_id", "eval_id", "评价ID", "评价id", "记录ID", "record_id", "id")
)

eval_time_col <- find_first_col(
  evaluation_id,
  c("评价时间", "评价日期", "feedback_time", "evaluation_time",
    "create_time", "created_at", "time", "date", "时间", "日期")
)

cat("\n=== evaluation评价反馈字段识别 ===\n")
cat("评价ID列：", eval_id_col, "\n")
cat("评价时间列：", eval_time_col, "\n")

if (!is.na(eval_id_col)) {
  feat_feedback <- evaluation_id %>%
    dplyr::filter(!is.na(idcard), !is.na(.data[[eval_id_col]])) %>%
    dplyr::distinct(idcard, .data[[eval_id_col]]) %>%
    dplyr::group_by(idcard) %>%
    dplyr::summarise(feedback_cnt = n(), .groups = "drop")
} else if (!is.na(eval_time_col)) {
  feat_feedback <- evaluation_id %>%
    dplyr::filter(!is.na(idcard), !is.na(.data[[eval_time_col]])) %>%
    dplyr::distinct(idcard, .data[[eval_time_col]]) %>%
    dplyr::group_by(idcard) %>%
    dplyr::summarise(feedback_cnt = n(), .groups = "drop")
} else {
  feat_feedback <- cnt_by_id(evaluation_id, "feedback_cnt")
}

feat_feedback <- feat_feedback %>%
  dplyr::mutate(
    feedback_cnt = replace_na(feedback_cnt, 0),
    has_feedback = as.integer(feedback_cnt > 0)
  )

cat("\n=== 满意度评价反馈模块统计 ===\n")
cat("参与评价人数：", nrow(feat_feedback), "\n")
print(summary(feat_feedback$feedback_cnt))


# =============================================================
# 5. 功能多样性：后续比较用，不进入聚类
# =============================================================

func_div <- base_may_id %>%
  dplyr::mutate(idcard = clean_id(idcard)) %>%
  dplyr::select(idcard) %>%
  dplyr::distinct() %>%
  dplyr::left_join(feat_assessment, by = "idcard") %>%
  dplyr::left_join(feat_familydoc,  by = "idcard") %>%
  dplyr::left_join(feat_drug,       by = "idcard") %>%
  dplyr::left_join(feat_hospital,   by = "idcard") %>%
  dplyr::left_join(feat_appt,       by = "idcard") %>%
  dplyr::left_join(feat_vaccine,    by = "idcard") %>%
  dplyr::mutate(
    across(ends_with("_cnt"), ~replace_na(., 0)),
    func_diversity =
      (assessment_cnt > 0) +
      (familydoc_cnt  > 0) +
      (drug_cnt       > 0) +
      (hospital_cnt   > 0) +
      (appt_cnt       > 0) +
      (vaccine_cnt    > 0)
  )


# =============================================================
# 6. 慢病标签
# =============================================================

chronic_id_raw <- add_idcard(chronic, "chronic")

chronic_type_col <- find_first_col(
  chronic_id_raw,
  c("GLDXLX", "慢病类型", "疾病类型", "慢病", "disease_type")
)

if (is.na(chronic_type_col)) {
  stop("慢病表中未找到 GLDXLX/慢病类型/疾病类型 字段。")
}

chronic_id <- chronic_id_raw %>%
  dplyr::rename(GLDXLX = all_of(chronic_type_col)) %>%
  dplyr::mutate(
    idcard = clean_id(idcard),
    GLDXLX = as.character(GLDXLX),
    GLDXLX = str_replace_all(GLDXLX, "，", ","),
    GLDXLX = str_replace_all(GLDXLX, "；", ","),
    GLDXLX = str_replace_all(GLDXLX, ";", ","),
    GLDXLX = str_replace_all(GLDXLX, "\\s+", "")
  ) %>%
  dplyr::filter(!is.na(idcard)) %>%
  dplyr::group_by(idcard) %>%
  dplyr::summarise(GLDXLX = paste(unique(na.omit(GLDXLX)), collapse = ","), .groups = "drop") %>%
  dplyr::mutate(
    gx = paste0(",", GLDXLX, ","),
    diabetes = as.integer(str_detect(gx, ",11,|,12,|,13,")),
    hypertension = as.integer(str_detect(gx, ",21,|,22,")),
    stroke = as.integer(str_detect(gx, ",31,")),
    copd = as.integer(str_detect(gx, ",41,|,42,")),
    chronic_n = diabetes + hypertension + stroke + copd,
    chronic_any = as.integer(chronic_n > 0),
    chronic_group = dplyr::case_when(
      chronic_n == 0 ~ "健康/无慢病",
      chronic_n == 1 ~ "单一慢病/高危",
      chronic_n >= 2 ~ "共病/多重高危"
    )
  ) %>%
  dplyr::select(
    idcard, GLDXLX, diabetes, hypertension, stroke, copd,
    chronic_n, chronic_any, chronic_group
  )


# =============================================================
# 7. 注册信息：性别、年龄
# =============================================================

cat("\n=== reg_info_id 列名检查 ===\n")
print(names(reg_info_id))

g_col <- find_first_col(reg_info_id, c("gender", "性别", "sex", "Sex"))

by_col <- find_first_col(
  reg_info_id,
  c("生日", "出生日期", "出生年月", "出生年月日",
    "birthday", "birth_date", "birthdate", "birthday_date",
    "birth", "Birth", "BIRTHDAY", "csrq", "CSRQ")
)

birth_year_col <- find_first_col(
  reg_info_id,
  c("birth_year", "出生年份", "出生年", "year_birth", "BirthYear")
)

age_col <- find_first_col(reg_info_id, c("age", "年龄", "Age", "实际年龄"))

cat("识别到性别列：", g_col, "\n")
cat("识别到生日列：", by_col, "\n")
cat("识别到出生年份列：", birth_year_col, "\n")
cat("识别到年龄列：", age_col, "\n")

reg_clean <- reg_info_id %>%
  dplyr::mutate(
    idcard = clean_id(idcard),
    gender = if (!is.na(g_col)) clean_gender(.data[[g_col]]) else NA_character_,
    birthday = if (!is.na(by_col)) parse_date_flexible(.data[[by_col]]) else as.Date(NA),
    birth_year = if (!is.na(birth_year_col)) suppressWarnings(as.numeric(.data[[birth_year_col]])) else NA_real_,
    age_reg = if (!is.na(age_col)) suppressWarnings(as.numeric(.data[[age_col]])) else NA_real_
  ) %>%
  dplyr::select(idcard, gender, birthday, birth_year, age_reg) %>%
  dplyr::distinct(idcard, .keep_all = TRUE)

cat("\n=== reg_clean 检查 ===\n")
cat("reg_clean人数：", nrow(reg_clean), "\n")
cat("性别缺失：", sum(is.na(reg_clean$gender)), "\n")
cat("年龄字段缺失：", sum(is.na(reg_clean$age_reg)), "\n")
cat("生日缺失：", sum(is.na(reg_clean$birthday)), "\n")


# =============================================================
# 8. 登录数据：后续比较用，不进入聚类
# =============================================================

cat("\n=== 处理登录数据 login_date.csv ===\n")
cat("login_raw 维度：", nrow(login_raw), "×", ncol(login_raw), "\n")
cat("login_raw 列名：\n")
print(names(login_raw))

login_id_candidates <- c(
  "idcard", "id_card", "id card", "身份证", "身份证号",
  "id_fudan", "id", "用户ID", "用户id", "user_id"
)

login_id_col <- login_id_candidates[login_id_candidates %in% names(login_raw)][1]

if (is.na(login_id_col)) {
  stop(paste0("login_date.csv中没有识别到ID列。当前列名：", paste(names(login_raw), collapse = ", ")))
}

login_clean <- login_raw %>%
  dplyr::rename(login_id_raw = all_of(login_id_col)) %>%
  dplyr::mutate(login_id_raw_clean = clean_id(login_id_raw))

match_as_idcard_n <- sum(login_clean$login_id_raw_clean %in% id_match_clean$idcard_clean, na.rm = TRUE)
match_as_fudan_n  <- sum(login_clean$login_id_raw_clean %in% id_match_clean$id_fudan_clean, na.rm = TRUE)

cat("login ID 与身份证号匹配人数：", match_as_idcard_n, "\n")
cat("login ID 与平台ID匹配人数：", match_as_fudan_n, "\n")

if (match_as_idcard_n >= match_as_fudan_n && match_as_idcard_n > 0) {
  login_clean <- login_clean %>%
    dplyr::mutate(idcard = login_id_raw_clean)
} else if (match_as_fudan_n > 0) {
  login_clean <- login_clean %>%
    dplyr::mutate(id_fudan_clean = login_id_raw_clean) %>%
    dplyr::left_join(
      id_match_clean %>% dplyr::select(id_fudan_clean, idcard_clean),
      by = "id_fudan_clean"
    ) %>%
    dplyr::mutate(idcard = idcard_clean)
} else {
  warning("登录表ID既未匹配身份证号，也未匹配平台ID，暂按原值作为idcard。")
  login_clean <- login_clean %>%
    dplyr::mutate(idcard = login_id_raw_clean)
}

login_clean <- login_clean %>%
  dplyr::mutate(idcard = clean_id(idcard)) %>%
  dplyr::filter(!is.na(idcard))

login_date_cols <- names(login_clean)[
  stringr::str_detect(names(login_clean), "^第\\s*\\d+\\s*次") |
    stringr::str_detect(names(login_clean), "登录日期") |
    stringr::str_detect(names(login_clean), "login_date")
]

login_date_cols <- setdiff(
  login_date_cols,
  c("login_id_raw", "login_id_raw_clean", "idcard", "id_fudan_clean", "idcard_clean")
)

if (length(login_date_cols) == 0) {
  login_date_cols <- setdiff(
    names(login_clean),
    c("login_id_raw", "login_id_raw_clean", "idcard",
      "id_fudan_clean", "idcard_clean", "建档日期", "reg_date")
  )
}

cat("识别到登录日期列数量：", length(login_date_cols), "\n")
print(head(login_date_cols, 10))

if (length(login_date_cols) == 0) {
  warning("未识别到登录日期列，登录指标将为空。")
  login_long <- tibble()
} else {
  login_long <- login_clean %>%
    dplyr::mutate(across(all_of(login_date_cols), as.character)) %>%
    pivot_longer(
      cols = all_of(login_date_cols),
      names_to = "login_order",
      values_to = "login_date_str"
    ) %>%
    dplyr::mutate(login_date = parse_date_flexible(login_date_str)) %>%
    dplyr::filter(!is.na(idcard), !is.na(login_date)) %>%
    dplyr::distinct(idcard, login_date, login_order, .keep_all = TRUE)
}

cat("login_long 行数：", nrow(login_long), "\n")
cat("login_long 唯一用户数：", ifelse(nrow(login_long) > 0, n_distinct(login_long$idcard), 0), "\n")

reg_date_col <- find_first_col(login_clean, c("建档日期", "reg_date", "注册日期", "create_date"))

if (!is.na(reg_date_col)) {
  login_reg_date <- login_clean %>%
    dplyr::select(idcard, reg_date_raw = all_of(reg_date_col)) %>%
    dplyr::mutate(reg_date = parse_date_flexible(reg_date_raw)) %>%
    dplyr::distinct(idcard, .keep_all = TRUE)
} else {
  login_reg_date <- login_clean %>%
    dplyr::select(idcard) %>%
    dplyr::distinct(idcard) %>%
    dplyr::mutate(reg_date = as.Date(NA))
}

if (nrow(login_long) > 0) {
  login_feat <- login_long %>%
    dplyr::group_by(idcard) %>%
    dplyr::summarise(
      login_cnt = n(),
      login_active_days = n_distinct(login_date),
      login_first_date = min(login_date, na.rm = TRUE),
      login_last_date = max(login_date, na.rm = TRUE),
      login_span_days = as.numeric(login_last_date - login_first_date + 1),
      login_active_months = n_distinct(lubridate::floor_date(login_date, "month")),
      .groups = "drop"
    ) %>%
    dplyr::left_join(login_reg_date %>% dplyr::select(idcard, reg_date), by = "idcard") %>%
    dplyr::mutate(
      days_since_reg = as.numeric(login_last_date - reg_date + 1),
      login_density = ifelse(login_span_days > 0, round(login_cnt / login_span_days, 4), NA_real_),
      login_per_active_day = ifelse(login_active_days > 0, round(login_cnt / login_active_days, 4), NA_real_),
      login_stickiness = ifelse(!is.na(days_since_reg) & days_since_reg > 0,
                                round(login_cnt / days_since_reg, 4),
                                NA_real_),
      repeat_login = as.integer(login_active_days >= 2),
      cross_month_login = as.integer(login_active_months >= 2),
      login_active = dplyr::case_when(
        login_cnt == 1 ~ "仅登录1次",
        login_cnt <= 3 ~ "低活跃（2-3次）",
        login_cnt <= 10 ~ "中活跃（4-10次）",
        login_cnt > 10 ~ "高活跃（>10次）",
        TRUE ~ "无登录记录"
      ),
      stickiness_level = dplyr::case_when(
        login_active_days == 1 ~ "单日登录",
        login_active_days >= 2 & login_active_days <= 7 ~ "低粘性",
        login_active_days >= 8 & login_active_days <= 30 ~ "中粘性",
        login_active_days > 30 ~ "高粘性",
        TRUE ~ "无登录记录"
      )
    ) %>%
    dplyr::select(
      idcard,
      login_cnt,
      login_active_days,
      login_first_date,
      login_last_date,
      login_span_days,
      login_active_months,
      login_density,
      login_per_active_day,
      login_stickiness,
      repeat_login,
      cross_month_login,
      login_active,
      stickiness_level
    )
} else {
  login_feat <- tibble(
    idcard = character(),
    login_cnt = numeric(),
    login_active_days = numeric(),
    login_first_date = as.Date(character()),
    login_last_date = as.Date(character()),
    login_span_days = numeric(),
    login_active_months = numeric(),
    login_density = numeric(),
    login_per_active_day = numeric(),
    login_stickiness = numeric(),
    repeat_login = numeric(),
    cross_month_login = numeric(),
    login_active = character(),
    stickiness_level = character()
  )
}

cat("\n=== 登录指标检查 ===\n")
cat("有登录记录用户数：", nrow(login_feat), "\n")
print(summary(login_feat$login_cnt))


# =============================================================
# 9. 构建用户主表
# =============================================================

user_df_all <- base_may_id %>%
  dplyr::mutate(idcard = clean_id(idcard)) %>%
  dplyr::select(idcard, any_of(c(
    "户籍所在区", "文化水平", "婚姻状况",
    "height", "weight", "bmi",
    "smoking", "drinking", "eating_hab", "regular_act"
  ))) %>%
  dplyr::distinct(idcard, .keep_all = TRUE) %>%
  dplyr::left_join(reg_clean %>% dplyr::mutate(idcard = clean_id(idcard)), by = "idcard") %>%
  dplyr::left_join(chronic_id %>% dplyr::mutate(idcard = clean_id(idcard)), by = "idcard") %>%
  dplyr::left_join(func_div %>% dplyr::mutate(idcard = clean_id(idcard)), by = "idcard") %>%
  dplyr::left_join(feat_reading %>% dplyr::mutate(idcard = clean_id(idcard)), by = "idcard") %>%
  dplyr::left_join(feat_feedback %>% dplyr::mutate(idcard = clean_id(idcard)), by = "idcard") %>%
  dplyr::left_join(
    bp_freq %>%
      dplyr::mutate(idcard = clean_id(idcard)) %>%
      dplyr::select(idcard, bp_bg_cnt, bp_bg_freq),
    by = "idcard"
  ) %>%
  dplyr::left_join(login_feat %>% dplyr::mutate(idcard = clean_id(idcard)), by = "idcard") %>%
  dplyr::mutate(
    across(ends_with("_cnt"), ~replace_na(., 0)),
    across(ends_with("_freq"), ~replace_na(., 0)),
    
    reading_cnt = replace_na(reading_cnt, 0),
    has_reading = as.integer(reading_cnt > 0),
    
    feedback_cnt = replace_na(feedback_cnt, 0),
    has_feedback = as.integer(feedback_cnt > 0),
    
    func_diversity = replace_na(func_diversity, 0),
    chronic_n = replace_na(chronic_n, 0),
    chronic_any = replace_na(chronic_any, 0),
    chronic_group = replace_na(chronic_group, "健康/无慢病"),
    
    bp_bg_cnt = replace_na(bp_bg_cnt, 0),
    bp_bg_freq = replace_na(bp_bg_freq, 0),
    
    login_cnt = replace_na(login_cnt, 0),
    login_active_days = replace_na(login_active_days, 0),
    login_span_days = replace_na(login_span_days, 0),
    login_active_months = replace_na(login_active_months, 0),
    login_density = replace_na(login_density, 0),
    login_per_active_day = replace_na(login_per_active_day, 0),
    login_stickiness = replace_na(login_stickiness, 0),
    repeat_login = replace_na(repeat_login, 0),
    cross_month_login = replace_na(cross_month_login, 0),
    login_active = replace_na(login_active, "无登录记录"),
    stickiness_level = replace_na(stickiness_level, "无登录记录"),
    has_login = as.integer(login_cnt > 0),
    
    age = dplyr::case_when(
      !is.na(age_reg) & age_reg > 0 & age_reg < 120 ~ age_reg,
      !is.na(birth_year) & birth_year > 1900 & birth_year < 2026 ~ 2025 - birth_year,
      !is.na(birthday) ~ as.numeric(difftime(as.Date("2025-05-27"), birthday, units = "days")) / 365.25,
      TRUE ~ NA_real_
    ),
    
    age = ifelse(age < 0 | age > 120, NA_real_, age),
    
    age_group = cut(
      age,
      breaks = c(0, 30, 45, 60, 120),
      labels = c("<30岁", "30-44岁", "45-59岁", "≥60岁"),
      right = FALSE
    ),
    
    gender = factor(gender),
    
    # =========================================================
    # 大功能板块变量：用于聚类
    # =========================================================
    
    # 1. 风险评估板块
    module_risk = assessment_cnt,
    has_module_risk = as.integer(module_risk > 0),
    
    # 2. 健康记录板块
    module_health_record = bp_bg_cnt,
    has_module_health_record = as.integer(module_health_record > 0),
    
    # 3. 预约服务板块：预约挂号 + 疫苗服务
    module_appointment = appt_cnt + vaccine_cnt,
    has_module_appointment = as.integer(module_appointment > 0),
    
    # 4. 医疗服务板块：家庭医生 + 网上配药 + 互联网医院
    module_medical = familydoc_cnt + drug_cnt + hospital_cnt,
    has_module_medical = as.integer(module_medical > 0),
    
    # 5. 科普服务板块：科普阅读次数
    module_science = reading_cnt,
    has_module_science = as.integer(module_science > 0),
    
    # 6. 评价反馈板块：evaluation.csv
    module_feedback = feedback_cnt,
    has_module_feedback = as.integer(module_feedback > 0),
    
    # 大板块多样性：后续比较用
    module_diversity =
      has_module_risk +
      has_module_health_record +
      has_module_appointment +
      has_module_medical +
      has_module_science +
      has_module_feedback,
    
    module_total_cnt =
      module_risk +
      module_health_record +
      module_appointment +
      module_medical +
      module_science +
      module_feedback,
    
    total_behavior_cnt_no_reading =
      assessment_cnt + familydoc_cnt + drug_cnt + hospital_cnt +
      appt_cnt + vaccine_cnt + bp_bg_cnt + feedback_cnt,
    
    total_behavior_cnt_with_reading =
      total_behavior_cnt_no_reading + reading_cnt,
    
    # APP使用痕迹：功能/健康记录/评价反馈/登录，不把科普阅读作为纳入标准
    has_any_app_behavior_no_reading = as.integer(
      func_diversity > 0 |
        bp_bg_cnt > 0 |
        feedback_cnt > 0 |
        login_cnt > 0
    )
  )

cat("\n=== user_df_all 构建后诊断 ===\n")
cat("user_df_all人数：", nrow(user_df_all), "\n")
cat("gender缺失：", sum(is.na(user_df_all$gender)), "\n")
cat("age缺失：", sum(is.na(user_df_all$age)), "\n")
cat("reading_cnt > 0人数：", sum(user_df_all$reading_cnt > 0), "\n")
cat("reading_cnt == 0人数：", sum(user_df_all$reading_cnt == 0), "\n")
cat("login_cnt > 0人数：", sum(user_df_all$login_cnt > 0), "\n")
cat("feedback_cnt > 0人数：", sum(user_df_all$feedback_cnt > 0), "\n")



# =============================================================
# 10. 老师建议版 + 潜在类别分析（LCA）
# =============================================================
# 分析逻辑：
#   第一层：先比较“注册未使用者”与“核心功能使用者”
#   第二层：只在“核心功能使用者”中做潜在类别分析（LCA）
#
# 为什么用LCA：
#   你的5个画像变量均为二分类变量：
#     1）是否使用风险评估
#     2）是否使用健康记录
#     3）是否使用预约服务
#     4）是否使用医疗服务
#     5）是否使用科普服务
#   LCA适合处理这类分类变量，比K-means更符合“用户画像/潜在类别”的统计逻辑。
#
# 注意：
#   - 登录、评价反馈、活跃度、粘性、功能多样性不进入LCA；
#   - 它们只用于LCA后比较不同类别的特征；
#   - 注册未使用者不进入LCA，而是单独作为第一层人群。
# =============================================================


# =============================================================
# 10.1 加载LCA需要的包
# =============================================================

if (!requireNamespace("poLCA", quietly = TRUE)) install.packages("poLCA")
library(poLCA)

# -------------------------------------------------------------
# 避免函数冲突：
# 有些包会覆盖 dplyr::select()，导致 dplyr::select(...) 报 unused arguments。
# 因此后续代码中已统一使用 dplyr::select()。
# -------------------------------------------------------------


# =============================================================
# 10.2 构建人口学信息完整的基础注册用户
# =============================================================

user_df_demo <- user_df_all %>%
  dplyr::filter(
    !is.na(idcard),
    !is.na(gender),
    !is.na(age),
    !is.na(age_group)
  ) %>%
  dplyr::mutate(
    # ---------------------------------------------------------
    # 五大核心功能板块多样性
    # ---------------------------------------------------------
    # 含义：用户使用过多少个核心功能板块。
    # 取值范围：0-5。
    # 0表示五大核心功能均未使用。
    module_diversity_5 =
      has_module_risk +
      has_module_health_record +
      has_module_appointment +
      has_module_medical +
      has_module_science,

    # 五大核心功能板块总使用次数
    # 不包含登录次数，不包含满意度评价次数。
    module_total_cnt_5 =
      module_risk +
      module_health_record +
      module_appointment +
      module_medical +
      module_science,

    # 第一层分组：
    # 注册未使用者 = 没有使用任何五大核心功能板块
    # 核心功能使用者 = 至少使用过一个五大核心功能板块
    core_use_status = dplyr::case_when(
      module_diversity_5 == 0 ~ "注册未使用者",
      module_diversity_5 > 0  ~ "核心功能使用者",
      TRUE ~ NA_character_
    ),

    core_use_status = factor(
      core_use_status,
      levels = c("注册未使用者", "核心功能使用者")
    ),

    no_core_function = as.integer(module_diversity_5 == 0),
    has_any_core_module = as.integer(module_diversity_5 > 0)
  )

cat("\n=== LCA版：基础注册用户分组 ===\n")
cat("人口学信息完整用户数：", nrow(user_df_demo), "\n")
cat("注册未使用者人数：", sum(user_df_demo$core_use_status == "注册未使用者", na.rm = TRUE), "\n")
cat("核心功能使用者人数：", sum(user_df_demo$core_use_status == "核心功能使用者", na.rm = TRUE), "\n")
print(table(user_df_demo$core_use_status, useNA = "ifany"))


# =============================================================
# 10.3 输出样本量表
# =============================================================

sample_flow_lca <- tibble(
  指标 = c(
    "原始基础信息记录数",
    "有效身份证号用户数",
    "人口学信息完整注册用户数",
    "注册未使用者人数",
    "核心功能使用者人数",
    "注册未使用者占比",
    "核心功能使用者占比",
    "有登录记录人数",
    "参与满意度评价人数"
  ),
  数值 = c(
    nrow(base_may),
    n_distinct(base_may_id$idcard),
    nrow(user_df_demo),
    sum(user_df_demo$core_use_status == "注册未使用者", na.rm = TRUE),
    sum(user_df_demo$core_use_status == "核心功能使用者", na.rm = TRUE),
    paste0(round(mean(user_df_demo$core_use_status == "注册未使用者", na.rm = TRUE) * 100, 2), "%"),
    paste0(round(mean(user_df_demo$core_use_status == "核心功能使用者", na.rm = TRUE) * 100, 2), "%"),
    sum(user_df_demo$has_login == 1, na.rm = TRUE),
    sum(user_df_demo$has_feedback == 1, na.rm = TRUE)
  )
)

write_csv(
  sample_flow_lca,
  paste0(out_path, "LCA版_结果1_样本量与注册使用分组.csv")
)

openxlsx::write.xlsx(
  sample_flow_lca,
  paste0(out_path, "LCA版_结果1_样本量与注册使用分组.xlsx"),
  overwrite = TRUE
)


# =============================================================
# 11. 第一层比较：注册未使用者 vs 核心功能使用者
# =============================================================

table_registered_vs_user_lca <- user_df_demo %>%
  dplyr::mutate(
    gender = factor(gender),
    chronic_any = factor(
      chronic_any,
      levels = c(0, 1),
      labels = c("无慢病/高危", "有慢病/高危")
    ),
    chronic_group = factor(chronic_group),
    文化水平 = if ("文化水平" %in% names(.)) factor(文化水平) else factor(NA),

    has_login = factor(
      has_login,
      levels = c(0, 1),
      labels = c("无登录记录", "有登录记录")
    ),

    has_feedback = factor(
      has_feedback,
      levels = c(0, 1),
      labels = c("未参与评价", "参与评价")
    ),

    has_reading = factor(
      has_reading,
      levels = c(0, 1),
      labels = c("无科普阅读", "有科普阅读")
    ),

    stickiness_level = factor(stickiness_level),
    login_active = factor(login_active)
  ) %>%
  dplyr::select(
    core_use_status,

    age,
    age_group,
    gender,
    文化水平,

    chronic_any,
    chronic_group,
    chronic_n,

    has_login,
    login_cnt,
    login_active_days,
    login_span_days,
    login_stickiness,
    login_active,
    stickiness_level,

    has_reading,
    reading_cnt,
    has_feedback,
    feedback_cnt
  ) %>%
  tbl_summary(
    by = core_use_status,
    statistic = list(
      all_continuous() ~ "{median} ({p25}, {p75})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    label = list(
      age ~ "年龄",
      age_group ~ "年龄组",
      gender ~ "性别",
      文化水平 ~ "文化水平",
      chronic_any ~ "慢病/高危情况",
      chronic_group ~ "慢病/高危负担分组",
      chronic_n ~ "慢病/高危标签数量",

      has_login ~ "是否有登录记录",
      login_cnt ~ "登录次数",
      login_active_days ~ "登录活跃天数",
      login_span_days ~ "登录跨度天数",
      login_stickiness ~ "登录粘性得分",
      login_active ~ "登录活跃分层",
      stickiness_level ~ "粘性分层",

      has_reading ~ "是否有科普阅读",
      reading_cnt ~ "科普阅读次数",
      has_feedback ~ "是否参与满意度评价",
      feedback_cnt ~ "满意度评价次数"
    ),
    missing = "ifany"
  ) %>%
  add_p(
    test = list(
      all_continuous() ~ "kruskal.test",
      all_categorical() ~ "chisq.test"
    )
  ) %>%
  bold_p(t = 0.05) %>%
  bold_labels() %>%
  modify_caption("**表1 注册未使用者与核心功能使用者的人口学、健康及APP接触特征比较**")

table_registered_vs_user_lca %>%
  as_flex_table() %>%
  flextable::save_as_docx(
    path = paste0(out_path, "LCA版_表1_注册未使用者与核心功能使用者比较.docx")
  )

cat("✅ 表1 已保存：注册未使用者与核心功能使用者比较\n")


# =============================================================
# 11.1 图1：注册未使用者 vs 核心功能使用者人数分布
# =============================================================

core_use_n_lca <- user_df_demo %>%
  dplyr::count(core_use_status, name = "N") %>%
  dplyr::mutate(
    占比 = round(N / sum(N) * 100, 2),
    标签 = paste0(N, "\n(", 占比, "%)")
  )

write_csv(
  core_use_n_lca,
  paste0(out_path, "LCA版_注册未使用与核心功能使用者人数.csv")
)

openxlsx::write.xlsx(
  core_use_n_lca,
  paste0(out_path, "LCA版_注册未使用与核心功能使用者人数.xlsx"),
  overwrite = TRUE
)

p_core_use_n_lca <- ggplot(core_use_n_lca, aes(x = core_use_status, y = N)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = 标签), vjust = -0.3, size = 4) +
  labs(
    title = "注册未使用者与核心功能使用者人数分布",
    x = NULL,
    y = "人数"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

ggsave(
  paste0(out_path, "LCA版_图1_注册未使用与核心功能使用者人数分布.png"),
  p_core_use_n_lca,
  dpi = 300,
  width = 6,
  height = 4
)


# =============================================================
# 12. 第二层：核心功能使用者中进行潜在类别分析（LCA）
# =============================================================

user_function_users <- user_df_demo %>%
  dplyr::filter(core_use_status == "核心功能使用者")

cat("\n=== LCA分析对象：核心功能使用者 ===\n")
cat("核心功能使用者人数：", nrow(user_function_users), "\n")


# =============================================================
# 12.1 构建LCA变量
# =============================================================
# poLCA要求分类变量从1开始编码。
# 因此将0/1改为：
#   1 = 未使用
#   2 = 使用
# =============================================================

lca_data <- user_function_users %>%
  dplyr::mutate(
    risk_lca = ifelse(has_module_risk == 1, 2, 1),
    record_lca = ifelse(has_module_health_record == 1, 2, 1),
    appointment_lca = ifelse(has_module_appointment == 1, 2, 1),
    medical_lca = ifelse(has_module_medical == 1, 2, 1),
    science_lca = ifelse(has_module_science == 1, 2, 1)
  ) %>%
  dplyr::select(
    idcard,
    risk_lca,
    record_lca,
    appointment_lca,
    medical_lca,
    science_lca
  )

# 检查每个LCA变量是否至少有两个取值
lca_var_names <- c("risk_lca", "record_lca", "appointment_lca", "medical_lca", "science_lca")

lca_var_check <- lca_data %>%
  dplyr::summarise(across(all_of(lca_var_names), ~n_distinct(.x, na.rm = TRUE))) %>%
  pivot_longer(everything(), names_to = "变量", values_to = "取值个数")

cat("\n=== LCA变量取值检查 ===\n")
print(lca_var_check)

if (any(lca_var_check$取值个数 < 2)) {
  stop("至少有一个LCA变量只有一个取值，不能用于LCA。请检查各功能板块是否有使用与未使用两种状态。")
}

# LCA公式
lca_formula <- cbind(
  risk_lca,
  record_lca,
  appointment_lca,
  medical_lca,
  science_lca
) ~ 1


# =============================================================
# 12.2 正式精简版：拟合3-4类LCA模型
# =============================================================
# nrep表示重复随机起点次数。
# nrep越大，越不容易陷入局部最优，但运行时间越长。
# 正式精简版设置为20；如果仍然太慢，可改为10。
# =============================================================

set.seed(42)

lca_models <- list()
lca_fit_stats <- tibble()

for (k in LCA_K_CANDIDATES) {
  cat("\n正在拟合", k, "类LCA模型...\n")

  fit_k <- poLCA::poLCA(
    formula = lca_formula,
    data = lca_data,
    nclass = k,
    nrep = LCA_NREP,
    maxiter = LCA_MAXITER,
    verbose = FALSE,
    na.rm = FALSE,
    graphs = FALSE
  )

  lca_models[[as.character(k)]] <- fit_k

  # 计算Entropy
  posterior <- fit_k$posterior
  entropy <- 1 + sum(posterior * log(posterior + 1e-10)) / (nrow(posterior) * log(k))

  # aBIC / SABIC
  n <- nrow(lca_data)
  sabic <- -2 * fit_k$llik + log((n + 2) / 24) * fit_k$npar

  lca_fit_stats <- dplyr::bind_rows(
    lca_fit_stats,
    tibble(
      类别数 = k,
      logLik = fit_k$llik,
      参数数 = fit_k$npar,
      AIC = fit_k$aic,
      BIC = fit_k$bic,
      aBIC = sabic,
      Entropy = round(entropy, 4),
      最小类别比例 = round(min(fit_k$P) * 100, 2),
      最大类别比例 = round(max(fit_k$P) * 100, 2)
    )
  )
}

cat("\n=== LCA模型拟合指标 ===\n")
print(lca_fit_stats)

write_csv(
  lca_fit_stats,
  paste0(out_path, "LCA版_结果2_LCA模型拟合指标.csv")
)

openxlsx::write.xlsx(
  lca_fit_stats,
  paste0(out_path, "LCA版_结果2_LCA模型拟合指标.xlsx"),
  overwrite = TRUE
)


# =============================================================
# 12.3 根据BIC选择最优模型
# =============================================================
# 一般LCA常用BIC作为类别数选择的重要依据。
# 你也可以结合：
#   - BIC最低
#   - Entropy较高
#   - 每类人数不能太小
#   - 类别是否有实际解释意义
# =============================================================

selected_K <- lca_fit_stats %>%
  dplyr::arrange(BIC) %>%
  dplyr::slice(1) %>%
  dplyr::pull(类别数)

cat("\n根据BIC选择的最优类别数：", selected_K, "\n")

best_lca <- lca_models[[as.character(selected_K)]]


# =============================================================
# 12.4 提取每个用户的类别归属
# =============================================================

lca_class_df <- tibble(
  idcard = lca_data$idcard,
  lca_class_raw = best_lca$predclass,
  lca_max_posterior = apply(best_lca$posterior, 1, max)
)

user_function_users <- user_function_users %>%
  dplyr::left_join(lca_class_df, by = "idcard") %>%
  dplyr::mutate(
    lca_class_raw = factor(
      lca_class_raw,
      levels = sort(unique(lca_class_raw)),
      labels = paste0("潜在类别", sort(unique(lca_class_raw)))
    )
  )

cat("\n=== 最优LCA模型类别人数 ===\n")
print(table(user_function_users$lca_class_raw, useNA = "ifany"))


# =============================================================
# 13. LCA类别条件概率表：命名依据
# =============================================================
# 条件概率含义：
#   在某个潜在类别中，用户使用某功能板块的概率。
# 例如：
#   风险评估使用概率 = 0.95
# 表示：
#   该潜在类别中用户使用风险评估的概率约为95%。
# =============================================================

# 辅助函数：从poLCA结果中提取“使用=2”的概率
extract_use_prob <- function(best_lca, var_name, chinese_name) {
  prob_mat <- best_lca$probs[[var_name]]

  # poLCA概率矩阵列名通常为1、2；2表示“使用”
  if ("2" %in% colnames(prob_mat)) {
    use_prob <- prob_mat[, "2"]
  } else {
    # 如果没有列名，就默认第二列为“使用”
    use_prob <- prob_mat[, 2]
  }

  tibble(
    lca_class_num = seq_along(use_prob),
    功能板块 = chinese_name,
    使用概率 = round(use_prob * 100, 2)
  )
}

lca_prob_long <- dplyr::bind_rows(
  extract_use_prob(best_lca, "risk_lca", "风险评估"),
  extract_use_prob(best_lca, "record_lca", "健康记录"),
  extract_use_prob(best_lca, "appointment_lca", "预约服务"),
  extract_use_prob(best_lca, "medical_lca", "医疗服务"),
  extract_use_prob(best_lca, "science_lca", "科普服务")
) %>%
  dplyr::mutate(
    lca_class_raw = factor(
      paste0("潜在类别", lca_class_num),
      levels = paste0("潜在类别", sort(unique(lca_class_num)))
    )
  )

lca_prob_wide <- lca_prob_long %>%
  dplyr::select(lca_class_raw, 功能板块, 使用概率) %>%
  pivot_wider(names_from = 功能板块, values_from = 使用概率)

# 加入类别人数与占比
lca_class_n <- user_function_users %>%
  dplyr::count(lca_class_raw, name = "N") %>%
  dplyr::mutate(
    占核心功能使用者比例 = round(N / sum(N) * 100, 2),
    占全部人口学完整用户比例 = round(N / nrow(user_df_demo) * 100, 2)
  )

lca_profile <- lca_class_n %>%
  dplyr::left_join(lca_prob_wide, by = "lca_class_raw")

cat("\n=== LCA类别条件概率与人数 ===\n")
print(lca_profile)

write_csv(
  lca_profile,
  paste0(out_path, "LCA版_结果3_LCA类别条件概率_命名依据.csv")
)

openxlsx::write.xlsx(
  lca_profile,
  paste0(out_path, "LCA版_结果3_LCA类别条件概率_命名依据.xlsx"),
  overwrite = TRUE
)


# =============================================================
# 13.1 根据条件概率自动初步命名
# =============================================================
# 命名原则：
#   哪个功能板块的“使用概率”最高，就初步命名为什么类型。
#   如果两个功能概率都很高，可在结果出来后手动改成“综合型”名称。
# =============================================================

lca_profile_named <- lca_profile %>%
  dplyr::mutate(
    max_prob = pmax(
      风险评估,
      健康记录,
      预约服务,
      医疗服务,
      科普服务
    ),
    lca_class_name = dplyr::case_when(
      风险评估 == max_prob ~ "风险评估偏好型",
      健康记录 == max_prob ~ "健康记录管理型",
      预约服务 == max_prob ~ "预约服务主导型",
      医疗服务 == max_prob ~ "医疗服务利用型",
      科普服务 == max_prob ~ "科普服务偏好型",
      TRUE ~ "综合功能使用型"
    )
  )

lca_name_map <- lca_profile_named$lca_class_name
names(lca_name_map) <- as.character(lca_profile_named$lca_class_raw)

cat("\n=== LCA自动命名映射 ===\n")
print(lca_name_map)

user_function_users <- user_function_users %>%
  dplyr::mutate(
    lca_class = dplyr::recode(as.character(lca_class_raw), !!!lca_name_map),
    lca_class = factor(lca_class)
  )

# 更新命名后的画像表
lca_profile_named_output <- user_function_users %>%
  dplyr::group_by(lca_class) %>%
  dplyr::summarise(
    N = n(),
    占核心功能使用者比例 = round(n() / nrow(user_function_users) * 100, 2),
    占全部人口学完整用户比例 = round(n() / nrow(user_df_demo) * 100, 2),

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
    评价反馈参与率 = safe_prop(has_feedback == 1),
    .groups = "drop"
  )

write_csv(
  lca_profile_named_output,
  paste0(out_path, "LCA版_结果3_LCA类别命名后画像特征.csv")
)

openxlsx::write.xlsx(
  lca_profile_named_output,
  paste0(out_path, "LCA版_结果3_LCA类别命名后画像特征.xlsx"),
  overwrite = TRUE
)


# =============================================================
# 14. LCA类别热力图
# =============================================================

lca_prob_long_named <- lca_prob_long %>%
  dplyr::mutate(
    lca_class = dplyr::recode(as.character(lca_class_raw), !!!lca_name_map),
    lca_class = factor(lca_class)
  )

p_lca_heatmap <- ggplot(
  lca_prob_long_named,
  aes(x = 功能板块, y = lca_class, fill = 使用概率)
) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = paste0(使用概率, "%")), size = 4) +
  scale_fill_gradient(
    low = "#F7FBFF",
    high = "#2171B5",
    name = "使用概率（%）"
  ) +
  labs(
    title = "核心功能使用者潜在类别的功能板块使用概率",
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
  paste0(out_path, "LCA版_图2_LCA类别功能板块使用概率热力图.png"),
  p_lca_heatmap,
  dpi = 300,
  width = 8,
  height = 5
)

cat("✅ LCA类别热力图已保存\n")


# =============================================================
# 15. LCA类别行为特征比较
# =============================================================

table_lca_behavior <- user_function_users %>%
  dplyr::mutate(
    has_module_risk = factor(
      has_module_risk,
      levels = c(0, 1),
      labels = c("未使用", "使用")
    ),
    has_module_health_record = factor(
      has_module_health_record,
      levels = c(0, 1),
      labels = c("未使用", "使用")
    ),
    has_module_appointment = factor(
      has_module_appointment,
      levels = c(0, 1),
      labels = c("未使用", "使用")
    ),
    has_module_medical = factor(
      has_module_medical,
      levels = c(0, 1),
      labels = c("未使用", "使用")
    ),
    has_module_science = factor(
      has_module_science,
      levels = c(0, 1),
      labels = c("未使用", "使用")
    ),

    has_login = factor(
      has_login,
      levels = c(0, 1),
      labels = c("无登录记录", "有登录记录")
    ),
    has_feedback = factor(
      has_feedback,
      levels = c(0, 1),
      labels = c("未参与评价", "参与评价")
    ),
    has_reading = factor(
      has_reading,
      levels = c(0, 1),
      labels = c("无科普阅读", "有科普阅读")
    ),
    stickiness_level = factor(stickiness_level)
  ) %>%
  dplyr::select(
    lca_class,

    module_risk,
    module_health_record,
    module_appointment,
    module_medical,
    module_science,

    has_module_risk,
    has_module_health_record,
    has_module_appointment,
    has_module_medical,
    has_module_science,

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
  tbl_summary(
    by = lca_class,
    statistic = list(
      all_continuous() ~ "{median} ({p25}, {p75})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    label = list(
      module_risk ~ "风险评估板块使用次数",
      module_health_record ~ "健康记录板块使用次数",
      module_appointment ~ "预约服务板块使用次数",
      module_medical ~ "医疗服务板块使用次数",
      module_science ~ "科普服务板块使用次数",

      has_module_risk ~ "是否使用风险评估",
      has_module_health_record ~ "是否使用健康记录",
      has_module_appointment ~ "是否使用预约服务",
      has_module_medical ~ "是否使用医疗服务",
      has_module_science ~ "是否使用科普服务",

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
  add_p(
    test = list(
      all_continuous() ~ "kruskal.test",
      all_categorical() ~ "chisq.test"
    )
  ) %>%
  bold_p(t = 0.05) %>%
  bold_labels() %>%
  modify_caption("**表2 核心功能使用者不同潜在类别的行为特征比较**")

table_lca_behavior %>%
  as_flex_table() %>%
  flextable::save_as_docx(
    path = paste0(out_path, "LCA版_表2_核心功能使用者不同潜在类别行为特征比较.docx")
  )

cat("✅ 表2 已保存：核心功能使用者不同潜在类别行为特征比较\n")


# =============================================================
# 16. 合并最终分组：注册未使用者 + LCA类别
# =============================================================

user_registered_nonuse <- user_df_demo %>%
  dplyr::filter(core_use_status == "注册未使用者") %>%
  dplyr::mutate(
    lca_class_raw = NA,
    lca_class = NA_character_,
    lca_max_posterior = NA_real_,
    final_group = "注册未使用者"
  )

user_function_users_final <- user_function_users %>%
  dplyr::mutate(
    final_group = as.character(lca_class)
  )

user_final_lca <- dplyr::bind_rows(
  user_registered_nonuse,
  user_function_users_final
) %>%
  dplyr::mutate(
    final_group = factor(final_group)
  )

final_group_profile_lca <- user_final_lca %>%
  dplyr::group_by(final_group) %>%
  dplyr::summarise(
    N = n(),
    占全部人口学完整用户比例 = round(n() / nrow(user_final_lca) * 100, 2),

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

write_csv(
  final_group_profile_lca,
  paste0(out_path, "LCA版_最终人群画像概览.csv")
)

openxlsx::write.xlsx(
  final_group_profile_lca,
  paste0(out_path, "LCA版_最终人群画像概览.xlsx"),
  overwrite = TRUE
)

write_csv(
  user_df_demo,
  paste0(out_path, "LCA版_全部人口学完整用户数据.csv")
)

write_csv(
  user_function_users,
  paste0(out_path, "LCA版_核心功能使用者LCA分类数据.csv")
)

write_csv(
  user_final_lca,
  paste0(out_path, "LCA版_最终分组用户数据.csv")
)


# =============================================================
# 17. 完成提示
# =============================================================

cat("\n✅ LCA版分析全部完成！\n")
cat("分析逻辑：\n")
cat("1. 先比较注册未使用者 vs 核心功能使用者。\n")
cat("2. 再在核心功能使用者内部进行潜在类别分析（LCA）。\n")
cat("3. LCA变量为五大核心功能板块是否使用。\n")
cat("4. 登录、评价反馈、活跃度、粘性、功能多样性不进入LCA，仅作为后续比较变量。\n")
cat("\n主要输出文件：\n")
cat("LCA版_结果1_样本量与注册使用分组.xlsx\n")
cat("LCA版_表1_注册未使用者与核心功能使用者比较.docx\n")
cat("LCA版_结果2_LCA模型拟合指标.xlsx\n")
cat("LCA版_结果3_LCA类别条件概率_命名依据.xlsx\n")
cat("LCA版_结果3_LCA类别命名后画像特征.xlsx\n")
cat("LCA版_图2_LCA类别功能板块使用概率热力图.png\n")
cat("LCA版_表2_核心功能使用者不同潜在类别行为特征比较.docx\n")
cat("LCA版_最终人群画像概览.xlsx\n")
cat("LCA版_核心功能使用者LCA分类数据.csv\n")
