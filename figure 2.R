# 安装一次即可
# install.packages(c("readr", "dplyr", "tidyr", "stringr", "forcats", "ggplot2"))

library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(forcats)
library(ggplot2)

# 1. 读入 CSV
df <- read_csv("C:/Users/baobaop/OneDrive - The University of Melbourne/Desktop/PFL/figure 2.csv",
               show_col_types = FALSE)

# 2. 把第一列改名为 row_type，方便后面筛选
df <- df %>%
  rename(row_type = Study) %>%
  mutate(row_type = str_squish(row_type))   # 去掉多余空格

# 后面的列每一列是一篇研究
study_cols <- setdiff(names(df), "row_type")

# 3. 把“input variables”行拉成长格式：每行 = 一篇研究 + 一个变量
vars_long <- df %>%
  filter(row_type == "input variables") %>%
  pivot_longer(
    cols      = all_of(study_cols),
    names_to  = "study_full",
    values_to = "variable"
  ) %>%
  filter(!is.na(variable), variable != "") %>%
  mutate(
    variable   = str_squish(variable),
    study_full = str_squish(study_full)
  )

# 4. 统计每个变量被多少篇论文用到（每篇论文只算一次）
var_counts <- vars_long %>%
  distinct(study_full, variable) %>%
  count(variable, sort = TRUE)

# 选前 N 个变量画热图
top_n <- 20
top_vars <- var_counts %>%
  slice_max(n, n = top_n) %>%
  pull(variable)

# 5. 给每篇论文做一个简短标签：第一作者 + 年份
study_labels <- vars_long %>%
  distinct(study_full) %>%
  mutate(
    first_author = str_replace(study_full, ",.*", ""),
    year         = str_extract(study_full, "(19|20)\\d{2}"),
    study_lab    = if_else(is.na(year), first_author,
                           str_c(first_author, " ", year))
  )

# 6. 构建 presence/absence 数据框
heat_df <- vars_long %>%
  filter(variable %in% top_vars) %>%
  distinct(study_full, variable) %>%
  mutate(present = 1) %>%
  left_join(study_labels, by = "study_full") %>%
  # 变量按出现频次排序
  mutate(
    variable  = fct_reorder(variable,
                            var_counts$n[match(variable, var_counts$variable)]),
    # 研究按原顺序排（或者按 study_lab 排也可以）
    study_lab = factor(study_lab, levels = study_labels$study_lab)
  )

# 7. 画 presence/absence 热图
ggplot(heat_df, aes(x = study_lab, y = variable, fill = present)) +
  geom_tile(color = "grey85") +
  scale_fill_gradient(low = "white", high = "black", guide = "none") +
  labs(
    x = "Study",
    y = "Predictor variable",
    title = "Presence of key predictor variables across ML N-loss studies"
  ) +
  theme_bw(base_size = 11) +
  theme(
    axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1),
    panel.grid  = element_blank()
  )
