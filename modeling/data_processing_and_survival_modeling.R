# ==============================================================================
# 模块 1: 环境配置与基线表格数据提取 (Environment Setup & Baseline Extraction)
# ==============================================================================

# 加载核心包 (如果报错说明未安装，请使用 install.packages("包名") 安装)
library(tidyverse) # 数据清洗与操作核心包
library(haven)     # 读取 .xpt 格式数据
library(readr)     # 读取 .dat 格式数据
library(svglite)   # 保证后续输出的 SVG 图表字体可编辑 (Text Elements)

# 1. 自动构建标准化的输出目录结构
# 假设当前工作目录是 modeling/，我们将在上一级目录创建 output 及其子目录
dir.create("../output/results", recursive = TRUE, showWarnings = FALSE)
dir.create("../output/figures", recursive = TRUE, showWarnings = FALSE)

# 2. 定义批量读取与合并 G 和 H 周期的便捷函数
# 该函数会自动读取指定前缀的 xpt 文件，提取我们需要的变量，并按行合并两个周期
read_and_merge_xpt <- function(prefix_G, prefix_H, vars_to_keep) {
  # 构建文件路径
  file_G <- paste0("../data/", prefix_G, ".XPT")
  file_H <- paste0("../data/", prefix_H, ".XPT")
  
  # 读取数据并转换为全大写列名（防止大小写不一致报错），提取指定列
  # 注意：加入 any_of() 可以防止如果某周期缺少某变量时直接报错
  df_G <- read_xpt(file_G) %>% select(SEQN, any_of(vars_to_keep))
  df_H <- read_xpt(file_H) %>% select(SEQN, any_of(vars_to_keep))
  
  # 合并两个周期
  df_merged <- bind_rows(df_G, df_H)
  return(df_merged)
}

# 3. 提取各大模块的基线变量
# 人口学特征 (Demographics) & 抽样权重
vars_demo <- c("RIDAGEYR", "RIAGENDR", "RIDRETH3", "DMDEDUC2", "INDFMPIR", 
               "WTMEC2YR", "SDMVPSU", "SDMVSTRA")
df_demo <- read_and_merge_xpt("DEMO_G", "DEMO_H", vars_demo)

# 体格检查 (Examination) - BMI
vars_bmx <- c("BMXBMI")
df_bmx <- read_and_merge_xpt("BMX_G", "BMX_H", vars_bmx)

# 问卷调查 (Questionnaire) - 疾病史与生活方式
vars_smq <- c("SMQ020", "SMQ040") # 吸烟
df_smq <- read_and_merge_xpt("SMQ_G", "SMQ_H", vars_smq)

vars_alq <- c("ALQ101")           # 饮酒
df_alq <- read_and_merge_xpt("ALQ_G", "ALQ_H", vars_alq)

vars_mcq <- c("MCQ160B", "MCQ160C", "MCQ160E", "MCQ160F") # CVD病史 (注意原始数据列名可能为大写)
df_mcq <- read_and_merge_xpt("MCQ_G", "MCQ_H", vars_mcq)

vars_bpq <- c("BPQ020")           # 高血压
df_bpq <- read_and_merge_xpt("BPQ_G", "BPQ_H", vars_bpq)

vars_diq <- c("DIQ010")           # 糖尿病
df_diq <- read_and_merge_xpt("DIQ_G", "DIQ_H", vars_diq)

# 4. 将所有基线数据通过受试者编号 (SEQN) 进行左连接合并
df_baseline <- df_demo %>%
  left_join(df_bmx, by = "SEQN") %>%
  left_join(df_smq, by = "SEQN") %>%
  left_join(df_alq, by = "SEQN") %>%
  left_join(df_mcq, by = "SEQN") %>%
  left_join(df_bpq, by = "SEQN") %>%
  left_join(df_diq, by = "SEQN")

print("模块 1 执行完毕：基线特征合并成功。")

# ==============================================================================
# 模块 2: 死亡结局数据提取 (严格遵循 CDC 官方定宽字典标准)
# ==============================================================================

# 1. 定义读取死亡数据的函数 (完美复刻 R_ReadInProgramAllSurveys.R 的底层逻辑)
read_mortality_cdc <- function(file_path) {
  # 完全采用 CDC 2019 Linked Mortality File 官方设定的总列宽 (widths)
  # 以及官方推荐的列名 (col.names)
  df_temp <- read.fwf(
    file = file_path,
    widths = c(14, 1, 1, 3, 1, 1, 1, 4, 14, 1, 1, 3, 3, 3), 
    col.names = c("SEQN", "ELIGSTAT", "MORTSTAT", "UCOD_LEADING", "DIABETES",
                  "HYPERTEN", "DODQTR", "DODYEAR", "WGT_NEW", "SA_WGT_NEW",
                  "SMA_WGT_NEW", "PERMTH_INT", "PERMTH_EXM", "PERMTH_DIET"),
    colClasses = rep("character", 14), # 全部按字符读取，防止开头的0被自动吞掉
    fill = TRUE,
    strip.white = TRUE
  )
  
  # 2. 清洗并转换为后续需要使用的格式
  df_cleaned <- df_temp %>%
    as_tibble() %>%
    mutate(
      SEQN = as.numeric(SEQN),
      MORTSTAT = as.numeric(MORTSTAT),
      PERMTH_INT = as.numeric(PERMTH_INT)
    ) %>%
    # 仅保留符合随访资格的人群 (ELIGSTAT == "1")
    filter(ELIGSTAT == "1") %>%
    # 仅提取我们方案中需要的核心变量，丢弃冗余权重
    select(SEQN, MORTSTAT, UCOD_LEADING, PERMTH_INT)
  
  return(df_cleaned)
}

# 3. 自动读取并合并两个周期的死亡数据
mort_2011 <- read_mortality_cdc("../data/NHANES_2011_2012_MORT_2019_PUBLIC.dat")
mort_2013 <- read_mortality_cdc("../data/NHANES_2013_2014_MORT_2019_PUBLIC.dat")

df_mortality <- bind_rows(mort_2011, mort_2013)

print("模块 2 执行完毕：已严格依据 CDC 官方标准提取死亡数据。")

# ==============================================================================
# 模块 3: 队列整合与变量重编码 (Cohort Integration & Recoding)
# ==============================================================================

df_cohort_raw <- df_baseline %>%
  # 1. 连接死亡结局数据
  inner_join(df_mortality, by = "SEQN") %>%
  
  # 2. 根据字典进行严谨的重编码和 Factor 转换 (输出标签使用学术英文)
  mutate(
    # 性别
    Gender = factor(RIAGENDR, levels = c(1, 2), labels = c("Male", "Female")),
    
    # 种族
    Race = factor(RIDRETH3, levels = c(1, 2, 3, 4, 6, 7), 
                  labels = c("Mexican American", "Other Hispanic", "Non-Hispanic White", 
                             "Non-Hispanic Black", "Non-Hispanic Asian", "Other Race")),
    
    # 教育水平 (将拒绝回答 7 和不知道 9 设为 NA)
    Education = factor(case_when(
      DMDEDUC2 %in% c(1, 2) ~ "Less than high school",
      DMDEDUC2 == 3 ~ "High school/GED",
      DMDEDUC2 %in% c(4, 5) ~ "College or above",
      TRUE ~ NA_character_
    ), levels = c("Less than high school", "High school/GED", "College or above")),
    
    # 吸烟状态 (Smoked >= 100 cigarettes & Currently smoke)
    Smoking_Status = factor(case_when(
      SMQ020 == 2 ~ "Never",
      SMQ020 == 1 & SMQ040 %in% c(1, 2) ~ "Current",
      SMQ020 == 1 & SMQ040 == 3 ~ "Former",
      TRUE ~ NA_character_
    ), levels = c("Never", "Former", "Current")),
    
    # 饮酒状态
    Alcohol_Status = factor(case_when(
      ALQ101 == 1 ~ "Yes (>=12 drinks/yr)",
      ALQ101 == 2 ~ "No (<12 drinks/yr)",
      TRUE ~ NA_character_
    )),
    
    # 疾病史定义 (1 = Yes, 2 = No) - 合并为 CVD 病史
    History_CVD = factor(case_when(
      MCQ160B == 1 | MCQ160C == 1 | MCQ160E == 1 | MCQ160F == 1 ~ "Yes",
      MCQ160B == 2 & MCQ160C == 2 & MCQ160E == 2 & MCQ160F == 2 ~ "No",
      TRUE ~ NA_character_
    )),
    
    History_Hypertension = factor(ifelse(BPQ020 == 1, "Yes", ifelse(BPQ020 == 2, "No", NA))),
    History_Diabetes = factor(ifelse(DIQ010 == 1, "Yes", ifelse(DIQ010 %in% c(2,3), "No", NA))),
    
    # 定义结局变量：全因死亡和 CVD 特异性死亡
    All_Cause_Mortality = factor(MORTSTAT, levels = c(0, 1), labels = c("Alive", "Deceased")),
    
    # 按照方案定义：UCOD_LEADING == "001" 为 CVD 死亡
    CVD_Mortality = factor(case_when(
      MORTSTAT == 1 & UCOD_LEADING == "001" ~ "CVD Death",
      MORTSTAT == 1 & UCOD_LEADING != "001" ~ "Other Death",
      MORTSTAT == 0 ~ "Alive",
      TRUE ~ NA_character_
    ))
  )

# 3. 导出中间数据文件
write_csv(df_cohort_raw, "../output/results/01_raw_baseline_data.csv")

print("模块 3 执行完毕：初步队列已生成并保存至 output/results/。")



# ==============================================================================
# 模块 4: PAXMIN 数据提取与基础计算 (PAXMIN Extraction & Basic Aggregation)
# ==============================================================================
# 加载必要的包以防未加载
library(tidyverse)
library(haven)

print("正在处理 PAXMIN 数据，文件极大，请耐心等待（可能需要几分钟）...")

# 1. 定义处理单周期 PAXMIN 数据的核心函数
# 逻辑：提取 -> 算每天的有效分钟数与总运动量 -> 算每个人的有效天数与日均运动量 -> 释放内存
process_paxmin <- function(file_path) {
  
  # 读取大文件 (假设变量名为 PAXMTSM 代表 MIMS值，PAXDAYM 代表第几天)
  # 注意：如果你的 xpt 文件中 MIMS值的变量名不是 PAXMTSM，请根据数据字典修改下面这行
  df_raw <- read_xpt(file_path) %>%
    select(SEQN, PAXDAYM, PAXMTSM) 
  
  # Step A: 每天的汇总 (Daily Aggregation)
  df_daily <- df_raw %>%
    # 过滤掉缺失的 MIMS 分钟记录 (视作非佩戴或无效数据)
    filter(!is.na(PAXMTSM) & PAXMTSM >= 0) %>%
    group_by(SEQN, PAXDAYM) %>%
    summarise(
      Daily_Valid_Minutes = n(),             # 计算每天有多少分钟是有有效记录的
      Daily_Total_MIMS = sum(PAXMTSM),       # 把这一天的 MIMS 加起来
      .groups = "drop"
    )
  
  # 释放千万行的原始数据内存
  rm(df_raw)
  gc()
  
  # Step B: 每个人的汇总 (Individual Aggregation)
  df_individual <- df_daily %>%
    # 纳排标准：每天有效佩戴时间 >= 10小时 (600分钟)
    filter(Daily_Valid_Minutes >= 600) %>%
    group_by(SEQN) %>%
    summarise(
      Valid_Wear_Days = n(),                 # 计算满足条件的天数
      Avg_Daily_MIMS_Volume = mean(Daily_Total_MIMS), # 计算日均总运动量 (极重要的协变量)
      .groups = "drop"
    )
  
  return(df_individual)
}

# 2. 分别处理 G 周期和 H 周期，然后合并
# (请确保你的 PAXMIN 文件确实名为 PAXMIN_G.XPT 和 PAXMIN_H.XPT)
pax_G <- process_paxmin("../data/PAXMIN_G.XPT")
pax_H <- process_paxmin("../data/PAXMIN_H.XPT")

# 3. 合并两年周期的运动指标结果
df_pax_summary <- bind_rows(pax_G, pax_H)

print("模块 4 执行完毕：PAXMIN 数据已提炼为受试者层面的汇总指标。")




# ==============================================================================
# 模块 5: 数据筛选与 Flowchart 日志生成 (Cohort Selection & Flowchart Logging)
# ==============================================================================

# 1. 导入此前整合好的基线与结局数据
df_baseline <- read_csv("../output/results/01_raw_baseline_data.csv", show_col_types = FALSE)

# 2. 将 PAXMIN 汇总数据合并到主干数据上，并计算 4年权重
df_full_cohort <- df_baseline %>%
  left_join(df_pax_summary, by = "SEQN") %>%
  # 方案要求：因为合并了 11-12 和 13-14，计算 4 年权重
  mutate(Weight_4yr = WTMEC2YR / 2)

# 3. 初始化 Flowchart 日志的数据框
# 用于记录每一步还剩多少人，剔除了多少人
flowchart_log <- data.frame(
  Step = character(),
  Criteria = character(),
  N_Remaining = numeric(),
  N_Excluded = numeric(),
  stringsAsFactors = FALSE
)

# 定义一个辅助函数来记录日志
add_log <- function(log_df, step_name, criteria_desc, current_n, previous_n) {
  excluded <- previous_n - current_n
  log_df <- rbind(log_df, data.frame(
    Step = step_name,
    Criteria = criteria_desc,
    N_Remaining = current_n,
    N_Excluded = excluded
  ))
  return(log_df)
}

# ----------------- 开始严格的逐级筛选流程 ----------------- #

# Step 0: 初始队列 (合并了两个周期的所有人)
n_step0 <- nrow(df_full_cohort)
flowchart_log <- rbind(flowchart_log, data.frame(
  Step = "Step 0", Criteria = "Initial NHANES 2011-2014 Participants", 
  N_Remaining = n_step0, N_Excluded = 0
))

# Step 1: 纳排标准 1 - 年龄 >= 40 岁的成年人
df_step1 <- df_full_cohort %>% filter(RIDAGEYR >= 40)
flowchart_log <- add_log(flowchart_log, "Step 1", "Exclude age < 40 years", nrow(df_step1), n_step0)

# Step 2: 纳排标准 2 - 至少 3 天有效佩戴记录 (且每天 >= 10小时)
# 注意：没有 PAXMIN 记录的人会显示为 NA，这部分人也要剔除
df_step2 <- df_step1 %>% filter(!is.na(Valid_Wear_Days) & Valid_Wear_Days >= 3)
flowchart_log <- add_log(flowchart_log, "Step 2", "Exclude invalid accelerometer data (< 3 days or < 10 hrs/day)", nrow(df_step2), nrow(df_step1))

# Step 3: 纳排标准 3 - NDI 死亡随访数据完整
df_step3 <- df_step2 %>% filter(!is.na(All_Cause_Mortality) & !is.na(PERMTH_INT))
flowchart_log <- add_log(flowchart_log, "Step 3", "Exclude incomplete mortality data", nrow(df_step3), nrow(df_step2))

# Step 4: 纳排标准 4 - 关键协变量无严重缺失
# 将所有需要控制的协变量放入 complete.cases 中进行审查
df_final_cohort <- df_step3 %>%
  filter(complete.cases(
    Gender, Race, Education, INDFMPIR, BMXBMI, Smoking_Status, Alcohol_Status,
    History_CVD, History_Hypertension, History_Diabetes
  ))
flowchart_log <- add_log(flowchart_log, "Step 4", "Exclude missing key covariates", nrow(df_final_cohort), nrow(df_step3))

# ----------------- 筛选结束，导出成果 ----------------- #

# 4. 导出最终的清洗队列数据与流程图日志
write_csv(df_final_cohort, "../output/results/02_cleaned_cohort.csv")
write_csv(flowchart_log, "../output/results/03_flowchart_log.csv")

print("模块 5 执行完毕：数据筛选已完成！")
print("最终符合标准的分析队列人数为：")
print(nrow(df_final_cohort))
print("你可以前往 output/results/ 文件夹查看 03_flowchart_log.csv 用于绘制流程图。")



# ==============================================================================
# 模块 6: 高维时序数据预处理 - 1440分钟波形矩阵构建 
# (High-Dimensional Time-Series Pre-processing)
# ==============================================================================
library(tidyverse)
library(haven)

# 1. 导入最终保留的 5263 人名单
df_cohort <- read_csv("../output/results/02_cleaned_cohort.csv", show_col_types = FALSE)
valid_seqn <- df_cohort$SEQN

print("已加载 5263 名受试者名单，开始构建 1440 分钟波形矩阵...")

# 2. 定义处理波形的核心函数
extract_waveform <- function(file_path, valid_seqn_list) {
  
  # 读取大文件，但这次我们“只”保留名单里的 5263 人的数据，极大节省内存
  df_raw <- read_xpt(file_path) %>%
    select(SEQN, PAXDAYM, PAXMTSM) %>%
    filter(SEQN %in% valid_seqn_list)
  
  # Step A: 生成分钟索引 (Minute Index)
  # NHANES 数据每天固定为 1440 行，对应 00:00 - 23:59
  df_minuted <- df_raw %>%
    group_by(SEQN, PAXDAYM) %>%
    # 按行号生成 1 到 1440 的分钟序号
    mutate(Minute_Idx = row_number()) %>%
    ungroup()
  
  # Step B: 跨天波形聚合 (Waveform Aggregation)
  # 把一个人多天的相同分钟（比如都是早上 8:01）的数据进行平均
  # 这里同时处理了非佩戴时间：NA 被移除，保留有效信号的平均值
  df_aggregated <- df_minuted %>%
    group_by(SEQN, Minute_Idx) %>%
    summarise(
      Mean_MIMS = mean(PAXMTSM, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    # 处理由于某分钟所有天数都是 NA 导致的 NaN，替换为 0 (视作静息/睡眠)
    mutate(Mean_MIMS = ifelse(is.nan(Mean_MIMS) | is.na(Mean_MIMS), 0, Mean_MIMS))
  
  # 释放内存
  rm(df_raw, df_minuted)
  gc()
  
  return(df_aggregated)
}

# 3. 分别提取 G 周期和 H 周期的波形数据
print("正在提取 2011-2012 (G 周期) 波形...")
wave_G <- extract_waveform("../data/PAXMIN_G.XPT", valid_seqn)

print("正在提取 2013-2014 (H 周期) 波形...")
wave_H <- extract_waveform("../data/PAXMIN_H.XPT", valid_seqn)

# 4. 合并两周期的长数据格式
wave_combined_long <- bind_rows(wave_G, wave_H)

# 5. 透视展开为 1440 列的宽矩阵 (Pivot to Wide Matrix)
# 这就是我们要喂给 AI 聚类算法的最终格式
print("正在将波形数据展平为 1440 列的高维矩阵...")
df_waveform_matrix <- wave_combined_long %>%
  pivot_wider(
    names_from = Minute_Idx,
    names_prefix = "Min_",
    values_from = Mean_MIMS
  )

# 6. 保存波形矩阵
write_csv(df_waveform_matrix, "../output/results/04_waveform_matrix.csv")

print("模块 6 执行完毕！")
print(paste("波形矩阵的维度为：", nrow(df_waveform_matrix), "行，", ncol(df_waveform_matrix), "列。"))
print("矩阵已保存为 04_waveform_matrix.csv。接下来可以交接给 Python 进行 AI 聚类了！")


# ==============================================================================
# 模块 7: 表型聚类结果与主队列数据合并 (Merge Phenotypes with Cohort)
# ==============================================================================

# 加载核心数据处理包
library(tidyverse)

# 1. 定义文件路径 (假设当前工作目录为 modeling/)
path_cohort <- "../output/results/02_cleaned_cohort.csv"
path_pheno <- "../output/results/06_final_phenotypes_renamed.csv"
path_output <- "../output/results/07_merged_analysis_cohort.csv"

# 2. 读取数据
print("正在读取清理后的主队列数据 (02_cleaned_cohort.csv)...")
df_cohort <- read_csv(path_cohort, show_col_types = FALSE)

print("正在读取 Python 生成的聚类表型数据 (06_final_phenotypes_renamed.csv)...")
df_pheno <- read_csv(path_pheno, show_col_types = FALSE)

# 3. 数据合并 (基于受试者编号 SEQN)
print("正在通过 SEQN 合并数据集...")
df_merged <- df_cohort %>%
  left_join(df_pheno, by = "SEQN")

# 4. 数据预处理：将新合并的表型变量转换为因子 (Factor)，并设置参考组
# 为后续的 Table 1 和 Cox 回归做准备
# 提示：你可以根据临床意义调整 reference 组（这里暂定 Midday-Dominant 为对照组）
df_merged <- df_merged %>%
  mutate(
    Chronobiological_Phenotype = factor(
      Chronobiological_Phenotype, 
      levels = c("Midday-Dominant", "Morning-Dominant", "Evening-Dominant")
    )
  )

# 5. 检查合并结果
# 确认是否有未能成功匹配表型的受试者
missing_pheno_count <- sum(is.na(df_merged$Chronobiological_Phenotype))
if(missing_pheno_count > 0) {
  warning(paste("警告：有", missing_pheno_count, "名受试者未能匹配到聚类表型，请检查数据！"))
} else {
  print("数据合并完美契合，所有受试者均已获得表型标签！")
}

# 6. 导出最终用于生存分析的完整数据集
write_csv(df_merged, path_output)
print(paste("包含时序表型的最终分析数据集已保存至:", path_output))
print("--- 模块 7 执行完毕，准备进入加权统计分析阶段 ---")



# ==============================================================================
# 模块 8: 协变量衍生与清洗 (Covariate Derivation & Data Preprocessing) - 修正版
# ==============================================================================

library(tidyverse)

# 1. 定义路径
path_input <- "../output/results/07_merged_analysis_cohort.csv"
path_output <- "../output/results/08_derived_cohort.csv"

print("正在读取合并后的数据集...")
df <- read_csv(path_input, show_col_types = FALSE)

print("正在进行变量衍生、异常值处理(7/9转NA)与因子化...")

# 2. 核心预处理管道
df_derived <- df %>%
  mutate(
    # ---------------------------------------------------------
    # A. 人口学特征 (Demographics)
    # ---------------------------------------------------------
    Sex = factor(RIAGENDR, levels = c(1, 2), labels = c("Male", "Female")),
    
    Race = case_when(
      RIDRETH3 %in% c(1, 2) ~ "Hispanic",
      RIDRETH3 == 3 ~ "Non-Hispanic White",
      RIDRETH3 == 4 ~ "Non-Hispanic Black",
      RIDRETH3 == 6 ~ "Non-Hispanic Asian",
      TRUE ~ "Other"
    ),
    Race = factor(Race, levels = c("Non-Hispanic White", "Non-Hispanic Black", "Hispanic", "Non-Hispanic Asian", "Other")),
    
    Education = case_when(
      DMDEDUC2 %in% c(1, 2) ~ "Less than high school",
      DMDEDUC2 == 3 ~ "High school or equivalent",
      DMDEDUC2 %in% c(4, 5) ~ "College or above",
      TRUE ~ NA_character_
    ),
    Education = factor(Education, levels = c("Less than high school", "High school or equivalent", "College or above")),
    
    Income_PIR_Category = case_when(
      INDFMPIR < 1.0 ~ "Low (<1.0)",
      INDFMPIR >= 1.0 & INDFMPIR < 3.0 ~ "Medium (1.0-3.0)",
      INDFMPIR >= 3.0 ~ "High (>=3.0)",
      TRUE ~ NA_character_
    ),
    Income_PIR_Category = factor(Income_PIR_Category, levels = c("High (>=3.0)", "Medium (1.0-3.0)", "Low (<1.0)")),
    
    # ---------------------------------------------------------
    # B. 生活方式 (Lifestyle Factors)
    # ---------------------------------------------------------
    BMI_Category = case_when(
      BMXBMI < 25.0 ~ "Normal (<25.0)",
      BMXBMI >= 25.0 & BMXBMI < 30.0 ~ "Overweight (25.0-29.9)",
      BMXBMI >= 30.0 ~ "Obese (>=30.0)",
      TRUE ~ NA_character_
    ),
    BMI_Category = factor(BMI_Category, levels = c("Normal (<25.0)", "Overweight (25.0-29.9)", "Obese (>=30.0)")),
    
    # 吸烟状态：严格依据 SMQ020 和 SMQ040 两个变量
    Smoking_Status = case_when(
      SMQ020 == 2 ~ "Never",
      SMQ020 == 1 & SMQ040 == 3 ~ "Former",
      SMQ020 == 1 & SMQ040 %in% c(1, 2) ~ "Current",
      TRUE ~ NA_character_
    ),
    Smoking_Status = factor(Smoking_Status, levels = c("Never", "Former", "Current")),
    
    # 饮酒状态：依据 ALQ101
    Drinking_Status = case_when(
      ALQ101 == 1 ~ "Current/Former Drinker",
      ALQ101 == 2 ~ "Non-drinker",
      TRUE ~ NA_character_
    ),
    Drinking_Status = factor(Drinking_Status, levels = c("Non-drinker", "Current/Former Drinker")),
    
    # ---------------------------------------------------------
    # C. 慢性病史 (Chronic Conditions)
    # ---------------------------------------------------------
    # 糖尿病
    Diabetes = case_when(
      DIQ010 == 1 ~ "Yes",
      DIQ010 %in% c(2, 3) ~ "No",
      TRUE ~ NA_character_
    ),
    Diabetes = factor(Diabetes, levels = c("No", "Yes")),
    
    # 高血压
    Hypertension = case_when(
      BPQ020 == 1 ~ "Yes",
      BPQ020 == 2 ~ "No",
      TRUE ~ NA_character_
    ),
    Hypertension = factor(Hypertension, levels = c("No", "Yes")),
    
    # 心血管疾病合并 (CVD) - 已修复
    # 严格按照你指标文件中的 4 个变量计算：MCQ160B, MCQ160C, MCQ160E, MCQ160F
    CVD_History = case_when(
      MCQ160B == 1 | MCQ160C == 1 | MCQ160E == 1 | MCQ160F == 1 ~ "Yes",
      MCQ160B == 2 & MCQ160C == 2 & MCQ160E == 2 & MCQ160F == 2 ~ "No",
      TRUE ~ NA_character_
    ),
    CVD_History = factor(CVD_History, levels = c("No", "Yes"))
  )

# 3. 结果检查与导出
print("--- 检查衍生变量是否成功生成 ---")
vars_to_check <- c("Sex", "Race", "Education", "Income_PIR_Category", "BMI_Category", 
                   "Smoking_Status", "Drinking_Status", "Diabetes", "Hypertension", "CVD_History")

# 打印新变量的分布，帮助你直观确认数据对不对
for(v in vars_to_check) {
  print(paste("变量:", v))
  print(table(df_derived[[v]], useNA = "ifany"))
  cat("\n")
}

write_csv(df_derived, path_output)
print(paste("成功！剔除了多余指标后，最终分析数据集已保存至:", path_output))

# ==============================================================================
# 模块 8.5: 数据瘦身与变量提取 (Data Trimming & Final Variable Selection)
# ==============================================================================

library(tidyverse)

# 1. 读取刚才模块 8 输出的、包含所有杂乱指标的文件
df_full <- read_csv("../output/results/08_derived_cohort.csv", show_col_types = FALSE)

# 2. 精准选取需要的列，彻底剔除原始 NHANES 代码和重复旧指标
print("正在剔除冗余变量并梳理最终列顺序...")

df_clean <- df_full %>%
  select(
    # --- 基础身份与抽样设计 ---
    SEQN, 
    Weight_4yr, 
    SDMVPSU, 
    SDMVSTRA,
    
    # --- 核心暴露因素 ---
    Chronobiological_Phenotype, 
    Avg_Daily_MIMS_Volume,
    
    # --- 结局变量 (保持数值型 0/1 供生存分析使用) ---
    PERMTH_INT, 
    MORTSTAT, 
    CVD_Mortality, 
    All_Cause_Mortality, # 这个如果你后续用 MORTSTAT 也可以不用，但我帮你留着备用
    
    # --- 人口学特征 ---
    RIDAGEYR,            # 年龄 (必须保留原始连续数值)
    Sex, 
    Race, 
    Education, 
    Income_PIR_Category,
    
    # --- 生活方式与体格测量 ---
    BMI_Category, 
    Smoking_Status, 
    Drinking_Status,
    
    # --- 基线慢性病史 ---
    Diabetes, 
    Hypertension, 
    CVD_History
  )

# 3. 覆盖保存为真正完美的终极版底表！
write_csv(df_clean, "../output/results/08_derived_cohort_clean.csv")

# 4. 打印最终干净的表头，让你安心
print("--- 瘦身完成！这是最终准备进入 Table 1 和 Cox 回归的极简表头 ---")
print(names(df_clean))


# ==============================================================================
# 模块 9: 基线特征 Table 1 生成 (Baseline Characteristics Table 1)
# 严格执行: 未加权与复杂抽样加权双轨输出机制
# ==============================================================================

# 加载必要的包
library(tidyverse)
library(survey)    # NHANES 复杂抽样加权核心包
library(tableone)  # 医学顶级期刊 Table 1 专用包

# 1. 读取绝对干净的最终底表
path_clean <- "../output/results/08_derived_cohort_clean.csv"
print("正在读取最终分析队列...")
df <- read_csv(path_clean, show_col_types = FALSE)

# 强制将所有分类变量转换为 Factor，否则 tableone 会将其视为连续变量或报错！
# 这是第一道学术防线
df <- df %>%
  mutate(across(c(Sex, Race, Education, Income_PIR_Category, BMI_Category, 
                  Smoking_Status, Drinking_Status, Diabetes, Hypertension, CVD_History, 
                  Chronobiological_Phenotype), as.factor))

# 2. 严格定义要在 Table 1 中展示的变量清单 (如果之前的模块丢了变量，这里必报错！)
# 暴露变量(表型)作为分组列，不放在 vars 里
myVars <- c("RIDAGEYR", "Sex", "Race", "Education", "Income_PIR_Category",
            "BMI_Category", "Smoking_Status", "Drinking_Status",
            "Diabetes", "Hypertension", "CVD_History", 
            "Avg_Daily_MIMS_Volume")

# 明确指定哪些是分类变量
catVars <- c("Sex", "Race", "Education", "Income_PIR_Category",
             "BMI_Category", "Smoking_Status", "Drinking_Status",
             "Diabetes", "Hypertension", "CVD_History")

# ------------------------------------------------------------------------------
# 步骤 A: 生成未加权 Table 1 (Unweighted) 
# 目的: 获取真实的样本量 (Unweighted N)
# ------------------------------------------------------------------------------
print("正在计算未加权基线特征 (Unweighted Table 1)...")
tab1_unweighted <- CreateTableOne(vars = myVars, 
                                  strata = "Chronobiological_Phenotype", 
                                  data = df, 
                                  factorVars = catVars,
                                  test = FALSE) # 这里不加权，所以我们不看它的 p 值

# 格式化并导出未加权结果
tab1_unweighted_mat <- print(tab1_unweighted, 
                             quote = FALSE, 
                             noSpaces = TRUE, 
                             printToggle = FALSE, 
                             showAllLevels = TRUE) # 强制显示所有分类的层级

write.csv(tab1_unweighted_mat, file = "../output/results/09_Table1_Unweighted.csv")
print("✅ 未加权 Table 1 已导出至: 09_Table1_Unweighted.csv (请在此表提取真实 N 数)")


# ------------------------------------------------------------------------------
# 步骤 B: 构建 NHANES 复杂抽样设计 (Complex Survey Design)
# 这是第二道学术防线: 权重或抽样单元一旦错误，这里直接崩溃报错！
# ------------------------------------------------------------------------------
print("正在构建 NHANES 复杂抽样加权设计矩阵...")
nhanes_design <- svydesign(id = ~SDMVPSU,      # 初级抽样单元
                           strata = ~SDMVSTRA, # 抽样分层
                           weights = ~Weight_4yr, # 4年联合权重
                           data = df, 
                           nest = TRUE)        # 嵌套设计

# ------------------------------------------------------------------------------
# 步骤 C: 生成复杂抽样加权 Table 1 (Weighted)
# 目的: 获取加权百分比 (Weighted %)、加权均值 (Weighted Mean) 和 加权标准误 (SE)，以及 P 值
# ------------------------------------------------------------------------------
print("正在计算复杂抽样加权基线特征 (Weighted Table 1) 与 P 值...")
# 注意：加权连续变量差异自动使用 svyglm (加权线性回归)
# 加权分类变量差异自动使用 svychisq (Rao-Scott 独立性检验) - 完全契合你的方案要求！
tab1_weighted <- svyCreateTableOne(vars = myVars, 
                                   strata = "Chronobiological_Phenotype", 
                                   data = nhanes_design, 
                                   factorVars = catVars)

# 格式化并导出加权结果
tab1_weighted_mat <- print(tab1_weighted, 
                           quote = FALSE, 
                           noSpaces = TRUE, 
                           printToggle = FALSE, 
                           showAllLevels = TRUE)

write.csv(tab1_weighted_mat, file = "../output/results/09_Table1_Weighted.csv")
print("✅ 复杂抽样加权 Table 1 已导出至: 09_Table1_Weighted.csv (请在此表提取加权 %、Mean(SE) 和 P 值)")

print("--- 模块 9 运行完美结束！所有统计学检验均已校正权重。---")


# ==============================================================================
# 模块 10: 复杂抽样加权 Cox 比例风险回归模型 (Survey-Weighted Cox Regression)
# ==============================================================================

# 加载核心包
library(tidyverse) 
library(survey)    
library(survival)  

# 1. 设置工作路径与读取数据
dir.create("../output/results", recursive = TRUE, showWarnings = FALSE)
print("正在加载清理后的分析底表...")
df_clean <- read_csv("../output/results/08_derived_cohort_clean.csv", show_col_types = FALSE)

# 2. 核心变量类型检查与转换 (修正版：精准处理因子与结局映射)
df_clean <- df_clean %>%
  mutate(
    # 协变量转换为因子 (参考你数据中表现的分类)
    Chronobiological_Phenotype = as.factor(Chronobiological_Phenotype),
    Sex = as.factor(Sex),
    Race = as.factor(Race),
    Education = as.factor(Education),
    Income_PIR_Category = as.factor(Income_PIR_Category),
    BMI_Category = as.factor(BMI_Category),
    Smoking_Status = as.factor(Smoking_Status),
    Drinking_Status = as.factor(Drinking_Status),
    Diabetes = as.factor(Diabetes),
    Hypertension = as.factor(Hypertension),
    CVD_History = as.factor(CVD_History),
    
    # 连续变量确保是数值
    RIDAGEYR = as.numeric(RIDAGEYR),
    Avg_Daily_MIMS_Volume = as.numeric(Avg_Daily_MIMS_Volume),
    PERMTH_INT = as.numeric(PERMTH_INT),
    
    # 【核心修复】：将文字分类重新严格映射为生存分析所需的 0 和 1 数值型
    # 全因死亡: Deceased 为 1，其他 (Alive) 为 0
    All_Cause_Mortality_Num = ifelse(All_Cause_Mortality == "Deceased", 1, 0),
    
    # 心血管死亡: 只有 CVD Death 为 1，其他 (Alive, Other Death) 全为 0 (删失)
    CVD_Mortality_Num = ifelse(CVD_Mortality == "CVD Death", 1, 0)
  )

# 3. 构建 NHANES 复杂抽样设计对象
print("正在构建复杂抽样设计矩阵...")
nhanes_design <- svydesign(
  id = ~SDMVPSU, 
  strata = ~SDMVSTRA, 
  weights = ~Weight_4yr, 
  data = df_clean, 
  nest = TRUE
)

# 4. 定义提取 HR, 95% CI 和 P 值的自定义提取函数
extract_cox_results <- function(model, model_name, outcome_name) {
  sum_mod <- summary(model)
  conf_int <- sum_mod$conf.int
  coef_mat <- sum_mod$coefficients
  
  target_rows <- grep("Chronobiological_Phenotype", rownames(conf_int))
  if(length(target_rows) == 0) return(NULL)
  
  res <- data.frame(
    Outcome = outcome_name,
    Model = model_name,
    Phenotype = rownames(conf_int)[target_rows],
    HR = conf_int[target_rows, "exp(coef)"],
    Lower_CI = conf_int[target_rows, "lower .95"],
    Upper_CI = conf_int[target_rows, "upper .95"],
    P_Value = coef_mat[target_rows, "Pr(>|z|)"]
  )
  
  res <- res %>%
    mutate(
      `HR (95% CI)` = sprintf("%.2f (%.2f-%.2f)", HR, Lower_CI, Upper_CI),
      `P Value` = ifelse(P_Value < 0.001, "<0.001", sprintf("%.3f", P_Value))
    ) %>%
    select(Outcome, Model, Phenotype, `HR (95% CI)`, `P Value`)
  
  return(res)
}

# 5. 定义要进入模型的公式 (Formulas)
covariates_m1 <- "Chronobiological_Phenotype"
covariates_m2 <- paste(covariates_m1, "+ RIDAGEYR + Sex + Race + Education + Income_PIR_Category")
covariates_m3 <- paste(covariates_m2, "+ BMI_Category + Smoking_Status + Drinking_Status + Diabetes + Hypertension + CVD_History + Avg_Daily_MIMS_Volume")

# 6. 开始循环计算 (注意结局变量名已改为带 _Num 的后缀)
print("正在执行加权 Cox 回归计算...")
results_list <- list()

# 使用我们刚刚新生成的纯数值型结局变量
outcomes <- c("All_Cause_Mortality_Num", "CVD_Mortality_Num")
models_formulas <- list("Model 1" = covariates_m1, "Model 2" = covariates_m2, "Model 3" = covariates_m3)

for (outcome in outcomes) {
  for (m_name in names(models_formulas)) {
    
    fml_str <- paste0("Surv(PERMTH_INT, ", outcome, ") ~ ", models_formulas[[m_name]])
    fml <- as.formula(fml_str)
    
    cat(sprintf("Running: %s -> %s\n", outcome, m_name))
    cox_fit <- svycoxph(fml, design = nhanes_design)
    
    res_df <- extract_cox_results(cox_fit, m_name, outcome)
    results_list[[length(results_list) + 1]] <- res_df
  }
}

# 7. 合并所有结果并导出为 CSV
final_cox_table <- bind_rows(results_list)
final_cox_table$Phenotype <- gsub("Chronobiological_Phenotype", "", final_cox_table$Phenotype)
# 为了表格美观，把结果里的后缀 _Num 去掉
final_cox_table$Outcome <- gsub("_Num", "", final_cox_table$Outcome)

output_path <- "../output/results/10_cox_regression_summary.csv"
write_csv(final_cox_table, output_path)

print(paste("恭喜！所有 Cox 回归模型运行完毕，结果已导出至:", output_path))
print(final_cox_table)



# ==============================================================================
# 模块 11 & 12: 亚组分层 Cox 回归、交互作用检验与高保真森林图绘制
# ==============================================================================

# 加载核心包
library(tidyverse)
library(survey)
library(survival)
library(svglite)   # 用于输出高保真、字体可编辑的 SVG
library(broom)     # 提取模型结果

# 1. 准备工作路径
dir.create("../output/results", recursive = TRUE, showWarnings = FALSE)
dir.create("../output/figures", recursive = TRUE, showWarnings = FALSE)

print("正在加载数据并进行亚组变量衍生...")
df_clean <- read_csv("../output/results/08_derived_cohort_clean.csv", show_col_types = FALSE)

# 2. 数据类型强化与亚组变量衍生
df_clean <- df_clean %>%
  mutate(
    # 强制将 Evening-Dominant 设为参考组 (Reference)，保持前后完全一致！
    Chronobiological_Phenotype = as.factor(Chronobiological_Phenotype),
    Chronobiological_Phenotype = relevel(Chronobiological_Phenotype, ref = "Evening-Dominant"),
    
    # 衍生年龄亚组变量 (仅限40岁及以上)
    RIDAGEYR = as.numeric(RIDAGEYR),
    Age_Group = as.factor(ifelse(RIDAGEYR >= 65, ">=65", "40-64")),
    
    # 确保结局指标严格为 0/1 数值型
    All_Cause_Mortality_Num = ifelse(All_Cause_Mortality == "Deceased", 1, 0),
    CVD_Mortality_Num = ifelse(CVD_Mortality == "CVD Death", 1, 0),
    PERMTH_INT = as.numeric(PERMTH_INT),
    
    # 确保其他亚组与协变量均为因子
    Sex = as.factor(Sex),
    BMI_Category = as.factor(BMI_Category),
    CVD_History = as.factor(CVD_History),
    Race = as.factor(Race),
    Education = as.factor(Education),
    Income_PIR_Category = as.factor(Income_PIR_Category),
    Smoking_Status = as.factor(Smoking_Status),
    Drinking_Status = as.factor(Drinking_Status),
    Diabetes = as.factor(Diabetes),
    Hypertension = as.factor(Hypertension),
    Avg_Daily_MIMS_Volume = as.numeric(Avg_Daily_MIMS_Volume)
  )

# 3. 构建全队列的复杂抽样设计对象
nhanes_design <- svydesign(
  id = ~SDMVPSU, strata = ~SDMVSTRA, weights = ~Weight_4yr, 
  data = df_clean, nest = TRUE
)

# 4. 定义亚组分析的基础核心参数
# 亚组分析的 4 个特征
subgroup_vars <- c("Sex", "Age_Group", "BMI_Category", "CVD_History")
# 两个结局
outcomes <- c("All_Cause_Mortality_Num", "CVD_Mortality_Num")
# Model 3 的所有原始协变量池
full_covariates <- c("RIDAGEYR", "Sex", "Race", "Education", "Income_PIR_Category", 
                     "BMI_Category", "Smoking_Status", "Drinking_Status", 
                     "Diabetes", "Hypertension", "CVD_History", "Avg_Daily_MIMS_Volume")

# 5. 核心计算循环：跑遍所有亚组和结局，提取 HR 和 P-interaction
results_list <- list()

for(outcome in outcomes) {
  print(paste("--------------------------------------------------"))
  print(paste("正在处理结局:", outcome))
  
  for(sub_var in subgroup_vars) {
    print(paste("  --> 分层变量:", sub_var))
    
    # 获取该亚组变量的所有类别 (如 Male, Female)
    levels_sub <- levels(df_clean[[sub_var]])
    
    # 动态构建 Model 3 的校正变量 (必须剔除当前用于分层的变量！)
    # 比如按性别分层时，模型里就不能再把性别当做协变量了，否则会报错
    current_covariates <- full_covariates[full_covariates != sub_var]
    
    # 【特殊处理】：如果是按 Age_Group 分层，要把连续年龄 RIDAGEYR 也剔除，避免共线性共振
    if(sub_var == "Age_Group") {
      current_covariates <- current_covariates[current_covariates != "RIDAGEYR"]
    }
    
    cov_string <- paste(current_covariates, collapse = " + ")
    
    # 5.1 计算交互作用 P 值 (P for interaction)
    # 方法：在全队列中使用包含乘积项 (Phenotype * Sub_Var) 的回归模型
    fml_int <- as.formula(paste0("Surv(PERMTH_INT, ", outcome, ") ~ Chronobiological_Phenotype * ", sub_var, " + ", cov_string))
    
    # 使用 tryCatch 防止极端情况报错死循环
    p_int_val <- NA
    tryCatch({
      mod_int <- svycoxph(fml_int, design = nhanes_design)
      # 使用 Wald 检验联合测试交互项的显著性
      term_test <- regTermTest(mod_int, as.formula(paste0("~Chronobiological_Phenotype:", sub_var)))
      p_int_val <- term_test$p[1]
    }, error = function(e){
      print(paste("    [警告] 交互作用检验失败:", e$message))
    })
    
    # 将 P_int 格式化
    p_int_str <- ifelse(is.na(p_int_val), "N/A", 
                        ifelse(p_int_val < 0.001, "<0.001", sprintf("%.3f", p_int_val)))
    
    # 5.2 循环计算该分层变量下的每一个具体类别 (Level)
    for(lvl in levels_sub) {
      
      # 取出子集设计对象
      sub_design <- subset(nhanes_design, get(sub_var) == lvl)
      
      # 跑 Cox 模型
      fml_sub <- as.formula(paste0("Surv(PERMTH_INT, ", outcome, ") ~ Chronobiological_Phenotype + ", cov_string))
      
      tryCatch({
        mod_sub <- svycoxph(fml_sub, design = sub_design)
        sum_mod <- summary(mod_sub)
        
        conf_int <- sum_mod$conf.int
        coef_mat <- sum_mod$coefficients
        
        # 提取 Midday 和 Morning 的结果
        target_rows <- grep("Chronobiological_Phenotype", rownames(conf_int))
        
        for(row_idx in target_rows) {
          phenotype_name <- gsub("Chronobiological_Phenotype", "", rownames(conf_int)[row_idx])
          
          hr <- conf_int[row_idx, "exp(coef)"]
          lower <- conf_int[row_idx, "lower .95"]
          upper <- conf_int[row_idx, "upper .95"]
          pval <- coef_mat[row_idx, "Pr(>|z|)"]
          
          results_list[[length(results_list) + 1]] <- data.frame(
            Outcome = outcome,
            Subgroup = sub_var,
            Level = lvl,
            Phenotype = phenotype_name,
            HR = hr,
            Lower_CI = lower,
            Upper_CI = upper,
            P_Value = pval,
            P_Interaction = p_int_str
          )
        }
      }, error = function(e){
        print(paste("    [警告] 在水平", lvl, "计算失败:", e$message))
      })
    }
  }
}

# 6. 整理汇总数据并导出表格
df_subgroup <- bind_rows(results_list) %>%
  mutate(
    Outcome_Name = ifelse(Outcome == "All_Cause_Mortality_Num", "All-Cause Mortality", "CVD Mortality"),
    HR_CI_Text = sprintf("%.2f (%.2f-%.2f)", HR, Lower_CI, Upper_CI)
  )

write_csv(df_subgroup, "../output/results/11_subgroup_analysis_results.csv")
print("亚组分析计算完成！结果已存为 11_subgroup_analysis_results.csv")


# ==============================================================================
# 森林图可视化 (ggplot2 基础绘制法，稳定不易报错)
# ==============================================================================
print("正在为两个结局分别绘制学术森林图...")

# 为了图表美观，给亚组变量加上中文或更好的英文标签用于显示
df_plot <- df_subgroup %>%
  mutate(
    # 将亚组类别和层级合并成一个显示标签
    Y_Label = paste0(Subgroup, ": ", Level),
    # 反转因子顺序，让森林图从上到下排列正确
    Y_Label = fct_rev(factor(Y_Label))
  )

# 画图函数
plot_forest <- function(data_subset, title_text, filename) {
  p <- ggplot(data_subset, aes(x = HR, y = Y_Label, color = Phenotype)) +
    # 绘制 HR 的点和 95% 置信区间的横线
    geom_pointrange(aes(xmin = Lower_CI, xmax = Upper_CI), 
                    position = position_dodge(width = 0.5), size = 0.8) +
    # 添加 HR=1 的无效线
    geom_vline(xintercept = 1, linetype = "dashed", color = "black") +
    # 分屏展示两个表型 (因为是相比于 Evening，我们要分别看 Midday 和 Morning)
    facet_wrap(~Phenotype) +
    # 对数坐标轴缩放 (标准森林图做法)
    scale_x_log10(breaks = c(0.2, 0.5, 1, 2, 5)) +
    # 添加交互 P 值的文本标签（放在右侧图表边缘）
    geom_text(aes(x = 5, label = paste0("P-int: ", P_Interaction)), 
              position = position_dodge(width = 0.5), size = 3, hjust = 1, color = "gray30") +
    theme_bw() +
    theme(
      text = element_text(size = 12),
      axis.title.y = element_blank(),
      axis.text.y = element_text(face = "bold", color = "black"),
      legend.position = "none", # 已经在分屏显示，不需要图例
      panel.grid.minor = element_blank()
    ) +
    labs(
      title = title_text,
      x = "Hazard Ratio (95% CI) - Log Scale\nReference: Evening-Dominant"
    )
  
  # 强制保存为 SVG，保证字体不转曲 (text format)
  svglite(file = paste0("../output/figures/", filename, ".svg"), width = 10, height = 7)
  print(p)
  dev.off()
}

# 绘制全因死亡森林图
plot_forest(df_plot %>% filter(Outcome_Name == "All-Cause Mortality"), 
            "Subgroup Analysis: All-Cause Mortality (Model 3)", 
            "12_ForestPlot_All_Cause")

# 绘制心血管死亡森林图
plot_forest(df_plot %>% filter(Outcome_Name == "CVD Mortality"), 
            "Subgroup Analysis: CVD Mortality (Model 3)", 
            "12_ForestPlot_CVD")

print("恭喜！两张超高颜值的 SVG 学术森林图已保存至 ../output/figures/ 文件夹下！")