# 01_variable_map.R —— 四层变量映射表
# .dta 变量名 <-> 问卷题号/Codebook <-> L2 CSV 中文名 <-> health_data.xlsx 英文名
# 用途：BMC Psychology 大修 #1/#5/#6/#8/#10/#12/#14（变量映射表与可复现性）
source("./R/00_setup.R")

rows <- function(concept, dta, item, label, csv_cn, analysis, coding, note = "") {
  data.frame(concept = concept, dta_var = dta, questionnaire_item = item,
             codebook_label = label, csv_cn_name = csv_cn,
             analysis_var = analysis, value_coding = coding, note = note,
             stringsAsFactors = FALSE)
}

M <- rbind(
  # ---------- 体力活动：IPAQ-SF 原始题（编辑 #1 核心） ----------
  rows("PA/是否参与", "da032_1_", "DA032[1]", "Intensive Physical Activity More than 10 Mins Each Time", "重度身体活动", "", "1 Yes / 2 No; 仅回忆每次>=10分钟的活动"),
  rows("PA/是否参与", "da032_2_", "DA032[2]", "Moderate Physical Activity More than 10 Mins Each Time", "中度身体活动", "", "1 Yes / 2 No"),
  rows("PA/是否参与", "da032_3_", "DA032[3]", "Light Physical Activity More than 10 Mins Each Time", "轻度身体活动", "", "1 Yes / 2 No"),
  rows("PA/每周天数", "da033_1_", "DA033[1]", "Days with Intensive Physical Activity", "每周剧烈活动的天数", "", "1-7 天；仅 DA032[1]=1 者回答"),
  rows("PA/每周天数", "da033_2_", "DA033[2]", "Days with Moderate Physical Activity", "每周中等身体活动的天数", "", "1-7 天"),
  rows("PA/每周天数", "da033_3_", "DA033[3]", "Days with Light Physical Activity", "每周轻度身体活动的天天数", "", "1-7 天；CSV 列名为笔误"),
  rows("PA/每日时长档1", "da034_1_", "DA034[1]", "Time with Intensive Physical Activity", "", "", "1 <2小时 / 2 >=2小时"),
  rows("PA/每日时长档1", "da034_2_", "DA034[2]", "Time with Moderate Physical Activity", "", "", "1 <2小时 / 2 >=2小时"),
  rows("PA/每日时长档1", "da034_3_", "DA034[3]", "Time with Light Physical Activity", "", "", "1 <2小时 / 2 >=2小时"),
  rows("PA/每日时长档2a", "da035_1_", "DA035[1]", "Time with Intensive Physical Activity", "", "", "1 <30分钟 / 2 >=30分钟；仅 DA034[1]=1 者回答"),
  rows("PA/每日时长档2a", "da035_2_", "DA035[2]", "Time with Moderate Physical Activity", "", "", "1 <30分钟 / 2 >=30分钟"),
  rows("PA/每日时长档2a", "da035_3_", "DA035[3]", "Time with Light Physical Activity", "", "", "1 <30分钟 / 2 >=30分钟"),
  rows("PA/每日时长档2b", "da036_1_", "DA036[1]", "Time with Intensive Physical Activity", "", "", "1 <4小时 / 2 >=4小时；仅 DA034[1]=2 者回答"),
  rows("PA/每日时长档2b", "da036_2_", "DA036[2]", "Time with Moderate Physical Activity", "", "", "1 <4小时 / 2 >=4小时"),
  rows("PA/每日时长档2b", "da036_3_", "DA036[3]", "Time with Light Physical Activity", "", "", "1 <4小时 / 2 >=4小时"),
  rows("PA/活动目的", "da037_1_", "DA037[1]", "Purpose for Intensive Physical Activity", "", "", "1 工作需要 / 2 娱乐 / 3 体育锻炼 / 4 其他", "#10 职业假说：比 hukou 更直接的工作性活动测量"),
  rows("PA/活动目的", "da037_2_", "DA037[2]", "Purpose for Moderate Physical Activity", "", "", "同上"),
  rows("PA/活动目的", "da037_3_", "DA037[3]", "Purpose for Light Physical Activity", "", "", "同上"),
  rows("PA/派生总量", "(derived)", "DA032-036 + IPAQ MET", "Total MET-minutes/week", "", "physical_activity", "days x minutes/day x MET (vigorous 8.0 / moderate 4.0 / light 3.3)", "编辑 #1 要求复现 17,940.75 与标准清洗截断"),
  rows("PA/派生分组", "(derived)", "600 / 3000 MET-min/wk", "Physical activity level", "", "physical_activity_level", "Low <600 / Moderate 600-3000 / High >=3000", "#12 要求说明与 IPAQ categorical scoring 的差异"),

  # ---------- CES-D-10（编辑 #5 去睡眠题） ----------
  rows("CES-D/1", "dc016", "DC016", "Bothered by Things", "过去一周感到抑郁的频率(部分)", "depression_score", "1 <1天 2 1-2天 3 3-4天 4 5-7天"),
  rows("CES-D/2", "dc017", "DC017", "Had Trouble Keeping Mind", "", "depression_score", "同上"),
  rows("CES-D/3", "dc018", "DC018", "Felt Depressed", "", "depression_score", "同上"),
  rows("CES-D/4", "dc019", "DC019", "I Felt Everything I Did Was An Effort", "", "depression_score", "同上"),
  rows("CES-D/5(反向)", "dc020", "DC020", "I Felt Hopeful about the Future", "", "depression_score", "同上，反向计分"),
  rows("CES-D/6", "dc021", "DC021", "I Felt Fearful", "", "depression_score", "同上"),
  rows("CES-D/7(睡眠题)", "dc022", "DC022", "My Sleep Was Restless", "过去一周感到睡眠不安的频率", "depression_score", "同上", "#5/#6 关键：与暴露端睡眠时长概念重叠，需做去此题敏感性"),
  rows("CES-D/8(反向)", "dc023", "DC023", "I Was Happy", "", "depression_score", "同上，反向计分"),
  rows("CES-D/9", "dc024", "DC024", "I Felt Lonely", "", "depression_score", "同上"),
  rows("CES-D/10", "dc025", "DC025", "I Could Not Get on", "", "depression_score", "同上"),
  rows("CES-D/总分", "(derived)", "DC016-025", "CES-D-10 total (0-30)", "心理健康(30分,越大越差)", "depression_score", "10 题 x 0-3 = 0-30", "筛查工具，#12 要求不用 severe depression 等诊断性标签"),
  rows("CES-D/分组", "(derived)", "", "", "", "depression_level", "", ""),

  # ---------- 认知（编辑 #12：0-31 构成） ----------
  rows("认知/定向", "dc001", "DC001", "Checking Year", "认知/年", "cognition_score", "正确=1", "0-31 = 定向5 + 序列7 5 + 绘画1 + 即时回忆10 + 延迟回忆10"),
  rows("认知/定向", "dc002", "DC002", "Checking Season", "认知/季节", "cognition_score", "正确=1"),
  rows("认知/定向", "dc003", "DC003", "Checking Date", "认知/日期", "cognition_score", "正确=1"),
  rows("认知/定向", "dc004", "DC004", "Checking Day", "认知/周", "cognition_score", "正确=1"),
  rows("认知/定向", "dc005", "DC005", "Checking Month", "认知/月", "cognition_score", "正确=1"),
  rows("认知/序列7", "dc007_1 ... dc007_5", "DC007[1-5]", "Result for 100-7 (5 subtractions)", "认知/序列7", "cognition_score", "每题正确=1，共5"),
  rows("认知/绘画", "dc009", "DC009", "Draw", "认知/绘画", "cognition_score", "正确=1"),
  rows("认知/即时回忆", "dc012_s1 ... dc012_s10", "DC012[1-10]", "Wordlist immediate recall (10 words)", "认知/即时记忆", "cognition_score", "每词1分，共10"),
  rows("认知/延迟回忆", "dc013_s1 ... dc013_s10", "DC013[1-10]", "Wordlist delayed recall (10 words)", "认知/延迟记忆", "cognition_score", "每词1分，共10"),
  rows("认知/单词记忆", "(derived)", "", "", "认知/单词记忆得分; 情景记忆(0~10分)", "", "即时+延迟均值或合计，需核对"),
  rows("认知/心智状况", "(derived)", "DC001-005 + DC007 + DC009", "Mental status 0-11", "心智状况(0~11分)", "", "定向5+序列7 5+绘画1"),
  rows("认知/派生总分", "(derived)", "", "", "认知能力(0~21分,越大越好)", "cognition_score", "论文口径 0-31", "与 CSV 的 0-21 口径不同，跨层比对须以 Codebook 为准"),
  rows("认知/自评记忆", "dc006", "DC006", "Self-Rated Memory", "自评记忆", "", ""),
  rows("认知/分组", "(derived)", "", "", "", "cognition_level", "", ""),

  # ---------- 生活方式三成分（编辑 #6） ----------
  rows("生活方式/吸烟史", "da046", "DA046", "Ever Smoked", "现在是否吸烟", "smoking", "1 是 / 2 否"),
  rows("生活方式/吸烟状态", "da047", "DA047", "Still Smoke or already Quit", "现在是否吸烟", "smoking", "1 仍然抽烟 / 2 戒烟 / 3 从未吸过烟", "#6：既往吸烟者与当前轻度吸烟者被合并，需 alternative coding 敏感性"),
  rows("生活方式/吸烟量", "da050_1", "DA050_1", "Current Cigarettes in One Day", "吸烟数量", "cigarettes_per_day; cigarettes_num", "0-200 支/天"),
  rows("生活方式/戒烟前量", "da050_2", "DA050_2", "Cigarettes in One Day Before Quit", "", "", "0-200 支/天"),
  rows("生活方式/饮酒频率", "da051", "DA051", "Frequency Drank Alcoholic Beverages in the Past Year", "现在是否饮酒", "drinking", "1 喝过 / 2 不喝（需核对编码）", "#6：<1次/月 把终身不饮与因病戒酒者合并"),
  rows("生活方式/每月频次", "da052", "DA052", "Frequncy Drinking Per Month in the Last Year", "现在是否饮酒", "drinking_l; drinking_level", "#6：恰好每天一次未落入任何类别"),
  rows("生活方式/夜间睡眠", "da030", "DA030", "During Last Month Average Hours of Actual Sleep", "晚上睡眠时间", "night_sleep_hours", "0-24 小时；-1=不知道", "#9：论文称 3 人缺失，分析表实际 0 缺失"),
  rows("生活方式/午睡", "da031", "DA031", "During Last Month Time for a Nap after Lunch", "午睡时间", "nap_hours", "0-300 分钟；-1=不知道"),
  rows("生活方式/派生", "(derived)", "DA030+DA031", "", "", "total_sleep_hours; sleep", "#6：7-8 / 6-7 / 8-9 小时边界重叠，须声明闭区间"),
  rows("生活方式/评分", "(derived)", "smoking+alcohol+sleep", "Unhealthy lifestyle score 0-9", "", "unhealthy_lifestyle_score", "三成分各 0-3 等权求和", "#6：等权与切点须论证；= smoking_level + drinking_l + sleep 精确成立"),
  rows("生活方式/风险分组", "(derived)", "0-3 / 4-6 / >=7", "", "", "lifestyle_risk_category", "预设切点（非 tertiles）", "#6：低风险组认知 18.30 < 中风险组 18.85 需解释"),

  # ---------- 协变量 ----------
  rows("协变量/性别", "ba001; ba002", "BA001; BA002", "Interviewer record R's gender; Reconfirm Gender", "性别", "gender", "1 Male / 2 Female"),
  rows("协变量/年龄", "ba003_1; xrage; xrage_HSF", "BA003_1", "What's your actual date of birth? Year; XRAge", "年龄", "age; age_group", "出生年推算"),
  rows("协变量/户口", "ba009", "BA009", "Type of HuKou", "户口4分类; 户口2分类", "hukou; rural", "农业 / 非农业 / 统一居民户等", "#10：农业户口≠当前务农或体力职业"),
  rows("协变量/教育", "ba010", "BA010", "What's the Highest Level of Education Now?", "教育; 教育统一分类", "education; education_level", "#10：高教育组仅 288 人(2.9%)，需 omnibus 与受教育年限敏感性"),
  rows("协变量/婚姻", "ba011", "BA011", "What's Your Marital Status", "婚姻", "marital_status", "分析表仅 Married/Unmarried 两类"),
  rows("协变量/慢病", "da003_s1 ... da003_s15; da002_s*", "DA003; DA002", "Doctor Diagnosed Disease [1-15]", "高血压; 糖尿病; 血脂异常; 中风; 记忆疾病", "hypertension; diabetes; dyslipidemia", "15 类医生确诊疾病；#8 排除条件定义来源"),
  rows("协变量/城乡", "ba008", "BA008", "Was It Village or City/Town?", "", "", ""),

  # ---------- 权重与抽样设计（编辑 #8） ----------
  rows("设计/个体权重", "INDV_weight; INDV_weight_ad2", "Weights.dta", "Individual Base Weight; Individual Weight with Response Adjustment", "", "", "加权主分析应用 INDV_weight_ad2", "#8：17,364 人有横截面权重"),
  rows("设计/家户权重", "HH_weight; HH_weight_ad1", "Weights.dta", "Household Base Weight; Household Weight with Response Adjustment", "", "", ""),
  rows("设计/PSU", "communityID", "Sample_Infor.dta", "Community ID", "社区编码", "", "svydesign 的 id=communityID"),
  rows("设计/家户", "householdID", "Sample_Infor.dta", "Household ID", "家庭编码", "household_ID", ""),
  rows("设计/样本框", "died; crosssection; iyear", "Sample_Infor.dta", "Whether Individual Died; Whether Cross-Section Sample", "死亡年份; 调查年份", "", "#8：区分 785 名未进入主访问卷者"),
  rows("设计/主键", "ID", "Sample_Infor.dta", "Individual ID", "受访者编码", "ID", "字符串，前导零保留"),

  # ---------- 就业/务农（编辑 #10 后半） ----------
  rows("就业/务农", "fa001", "FA001", "Has Farm Work", "", "", "1 是 / 2 否", "#10：可直接替代 hukou 检验职业假说"),
  rows("就业/非农工作", "fa004", "FA004", "Has Nonfarm Work", "是否工作", "", ""),
  rows("就业/退休", "fc001; ff001...", "WORK module", "Retirement-related", "是否退休; 正式退休年份; 正式退休月份", "", ""),
  rows("就业/务农时长", "fb005; fb006; fb007", "FB005-007", "Months/Days/Hours for Household Farm Work", "", "", "#10：务农强度的直接测量"),
  rows("就业/工作天数", "fc026; fd008; fc027; fd009", "FC026/FC027", "Days of Working per Week; Hours of Working per Day", "", "", ""),

  # ---------- 纳排（编辑 #8） ----------
  rows("纳排/模块指示", "_src_DEM; _src_HSF; _src_EXIT; _src_WGT", "(derived in L1')", "Module presence indicator", "", "", "1=该 ID 存在于对应模块", "_src_DEM=19395 与决定信一致"),
  rows("纳排/排除条件", "da003_s*; da002_s*", "DA003; DA002", "Diagnosed Disease", "中风; 记忆疾病; 高血压; 糖尿病; 血脂异常", "", "#8：定义 severe comorbidities，放宽排除敏感性")
)

out_csv <- file.path(DIR_OUT, "variable_map.csv")
write.csv(M, out_csv, row.names = FALSE, fileEncoding = "UTF-8")
cat("wrote", out_csv, "| rows:", nrow(M), "\n")
cat("\nconcept counts:\n"); print(table(M$concept))
cat("\nmapped to analysis_var:", sum(M$analysis_var != ""), "/", nrow(M), "\n")
cat("mapped to csv_cn_name :", sum(M$csv_cn_name != ""), "/", nrow(M), "\n")
