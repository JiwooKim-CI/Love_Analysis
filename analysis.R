# Love-project: manuscript analyses. Run via run_all.R.

packages <- c("dplyr","tidyr","ggplot2","scales","readxl","readr","tibble",
 "apaTables","officer","flextable","missForest","psych","knitr","tidyLPA","emmeans")

require_packages <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Install these packages first: ", paste(missing, collapse = ", "))
}
write_table <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(x, path, row.names = FALSE, na = "")
}
validate_data <- function(d, cfg) {
  if (!is.data.frame(d)) stop("Input must be a data.frame.")
  if (anyDuplicated(names(d))) stop("Duplicate column names.")
  if (!cfg$id %in% names(d)) stop("Missing identifier: ", cfg$id)
  if (anyNA(d[[cfg$id]]) || anyDuplicated(d[[cfg$id]])) stop("Identifiers must be unique and nonmissing.")
  if (!is.null(cfg$outcomes) && all(cfg$outcomes %in% names(d))) {
    if (!all(vapply(d[cfg$outcomes],is.numeric,logical(1)))) stop("Outcomes must be numeric.")
    if (any(vapply(d[cfg$outcomes],function(x) any(!is.finite(x) & !is.na(x)),logical(1)))) stop("Nonfinite outcome values.")
  }
  invisible(d)
}
item_groups <- function(prefix, k) setNames(lapply(seq_len(k), function(j)
  paste0(prefix, j, 1:10)), paste0(prefix, seq_len(k)))

stages <- list()


# ==================== 00_prepare ====================
stages[["00_prepare"]] <- function(cfg) {
# ------------------------------------------------------------
# Variable Naming Convention for Subscale Data
# ------------------------------------------------------------
# dep       : "dependence" subscale items
# indep     : "independence" subscale items
# depindep  : combined "dependence" + "independence" items
# cons      : "constraints" subscale items
# free      : "freedom" subscale items
# confree   : combined "constraints" + "freedom" items
# cont      : "control" subscale items
# no_cont   : "lack of control" subscale items
# contnocont: combined "control" + "lack of control" items
# ------------------------------------------------------------
# -------------------------------
# 1) Load packages
# -------------------------------
library(dplyr)


library(readxl)
library(apaTables)
library(officer)
library(flextable)
library(missForest)
library(readr)


library(psych)

library(knitr)


# -------------------------------
# 2) Load & clean data
# -------------------------------
dat <- read_xls(cfg$input_file)
names(dat) <- gsub("-", "", names(dat))

# Convert questionnaire items and satisfaction ratings to numeric scores.
# Keep demographic response labels for missForest to treat as categories.
score_vars <- c(grep("^[abcd][0-9]+$", names(dat), value = TRUE), "Q276", "Q277")
dat[score_vars] <- lapply(dat[score_vars], function(x) {
  if (is.numeric(x)) return(x)
  readr::parse_number(as.character(x), na = c("", "NA", "N/A"))
})

if (anyDuplicated(names(dat))) stop("Some column names are duplicated after removing hyphens.")
expected_items <- unlist(lapply(c(paste0("a", 1:3), paste0("b", 1:6),
                                    paste0("d", 1:6)), function(p) paste0(p, 1:10)))
missing_items <- setdiff(expected_items, names(dat))
if (length(missing_items)) stop("Missing items: ", paste(missing_items, collapse = ", "))
if (!all(vapply(dat[expected_items], is.numeric, logical(1))))
  stop("Some a, b, or d items are not numeric. Check how responses are coded.")


# -------------------------------
# 3) Imputation setup & execution
#    - Select variables; factorize chars; missForest imputation; merge back
# -------------------------------
###Information used for imputation
Q_vars <-c("Q267", "Q265", "Q268", "Q275") ## demographic information

abc_vars <- grep("^[abc][0-9]+$", names(dat), value = TRUE) ## questionnaires (Sternberg's love theory and ATTELS questions)


target_vars <- c(Q_vars, abc_vars)

if (length(setdiff(target_vars, names(dat)))) stop("A demographic variable needed for imputation is missing.")
df_impute <- dat[, target_vars]
if (any(vapply(df_impute, function(x) all(is.na(x)), logical(1))))
  stop("At least one variable selected for imputation has no observed responses.")
char_vars <- sapply(df_impute, is.character)
df_impute[, char_vars] <- lapply(df_impute[, char_vars], factor)

validate_data(dat, cfg)
raw_snapshot <- dat
saveRDS(dat, cfg$raw_file)
set.seed(123)
dat_imputed <- missForest(as.data.frame(df_impute))$ximp
### merged imputed data with existing data
dat[, intersect(names(dat), names(dat_imputed))] <- 
  dat_imputed[, intersect(names(dat), names(dat_imputed))]
# Impute ideal items while preserving the original imputed values
# of current items and demographic variables.

d_vars <- grep("^d[1-6](10|[1-9])$", names(dat), value = TRUE)

stopifnot(length(d_vars) == 60L)

stage1_snapshot <- dat
ideal_target_vars <- c(target_vars, d_vars)
df_ideal_impute <- as.data.frame(dat[, ideal_target_vars])

char_vars <- vapply(df_ideal_impute, is.character, logical(1))
df_ideal_impute[char_vars] <- lapply(df_ideal_impute[char_vars], factor)

if (any(vapply(df_ideal_impute, function(x) all(is.na(x)), logical(1))))
  stop("An ideal imputation variable has no observed responses.")

# Check missingness before imputation.
cat("Missing ideal responses before imputation:",
    sum(is.na(dat[, d_vars])), "\n")

# Impute ideal items using demographic and questionnaire variables.
set.seed(123)
ideal_imputed <- missForest(df_ideal_impute)$ximp

# Replace only the ideal items.
dat[, d_vars] <- ideal_imputed[, d_vars]

# Verify that all ideal items are complete.
stopifnot(!anyNA(dat[, d_vars]))

cat("Missing ideal responses after imputation:",
    sum(is.na(dat[, d_vars])), "\n")

# Verify the second pass changes only missing ideal responses.
unchanged <- setdiff(names(dat), d_vars)
stopifnot(identical(dat[unchanged], stage1_snapshot[unchanged]))
untouched <- setdiff(names(dat), c(target_vars, d_vars))
stopifnot(identical(dat[untouched], raw_snapshot[untouched]))
for (v in d_vars) {
 observed <- !is.na(raw_snapshot[[v]])
 stopifnot(identical(dat[[v]][observed], raw_snapshot[[v]][observed]))
}
stopifnot(!anyNA(dat[c(target_vars, d_vars)]))
write.csv(data.frame(Check=c("Stage 1 values preserved by stage 2", "Outcomes and other excluded columns unchanged", "Observed ideal responses unchanged", "All imputed inputs complete"), Passed=TRUE),
          "imputation_audit.csv", row.names=FALSE)
# Save the imputed data for subsequent analyses.
saveRDS(dat, cfg$imputed_file)


}


# ==================== 04_descriptives ====================
stages[["04_descriptives"]] <- function(cfg) {
library(dplyr)


library(readxl)
library(apaTables)
library(officer)
library(flextable)
library(missForest)
library(readr)


library(psych)

library(knitr)



dat <- readRDS(cfg$imputed_file)
dat_imputed <- dat

# Subscales reported in the manuscript. Each retains its original ten items.
current_groups <- list(dep=paste0("b1",1:10),indep=paste0("b2",1:10),
 cons=paste0("b3",1:10),free=paste0("b4",1:10),no_cont=paste0("b5",1:10),cont=paste0("b6",1:10))
for(nm in names(current_groups)) assign(nm,dat[current_groups[[nm]]])
int <- dat[paste0("a1",1:10)]; com <- dat[paste0("a2",1:10)]; pas <- dat[paste0("a3",1:10)]
current <- as.data.frame(lapply(current_groups,function(g) rowSums(dat[g])))
var_combinations <- combn(names(current), 2, simplify = FALSE)

cor_results <- sapply(var_combinations, function(pair) {
  result <- cor.test(current[[pair[1]]], current[[pair[2]]])
  c(correlation = result$estimate, p_value = result$p.value)
})


cor_results_df <- as.data.frame(t(cor_results))
names(cor_results_df) <- c("Correlation", "P-value")
cor_results_df$Variable1 <- sapply(var_combinations, `[`, 1)
cor_results_df$Variable2 <- sapply(var_combinations, `[`, 2)

cor_results_df |> kable(digits = 3)

# -------------------------------
# 6) Descriptive stats & APA correlation table
# -------------------------------
df_items <- dat_imputed[, grepl("^b[1-6](10|[1-9])$", names(dat_imputed))]
desc_stats <- psych::describe(df_items)[, c("n", "mean", "sd", "median", "min", "max", "skew", "kurtosis")] %>%
  round(2) %>%
  tibble::rownames_to_column(var = "Item")

doc <- read_docx()


desc_table <- flextable(desc_stats)
desc_table <- autofit(desc_table)
library(flextable)
doc <- body_add_par(doc, paste0("Table 1. Summary statistics for the ", ncol(df_items), " ATTELS current items."), style = "heading 1")
doc <- body_add_flextable(doc, desc_table)

print(doc, target = "ATTELS_Descriptive_Table.docx")

# -------------------------------
# 8a) Correlations between TLS and T-TELS
#     Excluding all shared items
# -------------------------------

# Specify shared item names in each scale
shared_a <- c("a110",
              "a23", "a24", "a25", "a26", "a28", "a29",
              "a36", "a39", "a310"
)

shared_b <- c(
  "b110",
  "b33", "b34", "b35", "b36", "b38", "b39",
  "b56", "b59", "b510"
)

# Check shared item names
stopifnot(
  length(unique(shared_a)) == 10,
  length(unique(shared_b)) == 10,
  all(shared_a %in% names(dat)),
  all(shared_b %in% names(dat))
)

# Remove shared items from TLS
int_reduced <- int[, !names(int) %in% shared_a]
com_reduced <- com[, !names(com) %in% shared_a]
pas_reduced <- pas[, !names(pas) %in% shared_a]

# Remove shared items from T-TELS
dep_reduced <- dep[, !names(dep) %in% shared_b]
cons_reduced <- cons[, !names(cons) %in% shared_b]
no_cont_reduced <- no_cont[, !names(no_cont) %in% shared_b]

# Check remaining item counts
stopifnot(
  ncol(int_reduced) == 9,
  ncol(com_reduced) == 4,
  ncol(pas_reduced) == 7,
  ncol(dep_reduced) == 9,
  ncol(cons_reduced) == 4,
  ncol(no_cont_reduced) == 7
)

# Calculate reduced TLS sum scores
trad_reduced <- data.frame(
  Intimacy   = rowSums(int_reduced),
  Commitment = rowSums(com_reduced),
  Passion    = rowSums(pas_reduced)
)

# Calculate reduced T-TELS sum scores
current_reduced <- data.frame(
  Dependence   = rowSums(dep_reduced),
  Independence = rowSums(indep),
  Constraints  = rowSums(cons_reduced),
  Freedom      = rowSums(free),
  `Lack of control` = rowSums(no_cont_reduced),
  Control      = rowSums(cont),
  check.names = FALSE
)

# Calculate Pearson correlations
cor_matrix <- cor(
  trad_reduced,
  current_reduced,
  method = "pearson"
)

# Calculate p-values
p_matrix <- matrix(
  NA_real_,
  nrow = 3,
  ncol = 6,
  dimnames = dimnames(cor_matrix)
)

for (i in 1:3) {
  for (j in 1:6) {
    
    test <- cor.test(
      trad_reduced[[i]],
      current_reduced[[j]],
      method = "pearson"
    )
    
    p_matrix[i, j] <- test$p.value
  }
}

# Display correlations and p-values
round(cor_matrix, 3)
print(p_matrix, digits = 5)

# Add significance markers
stars <- ifelse(
  p_matrix < .001, "**",
  ifelse(p_matrix < .01, "*", "")
)

# Generate Table 3
table3_reduced <- matrix(
  paste0(sprintf("%.3f", cor_matrix), stars),
  nrow = 3,
  ncol = 6,
  dimnames = dimnames(cor_matrix)
)

knitr::kable(
  table3_reduced,
  caption = paste(
    "Correlation Matrix Between TLS and T-TELS",
    "Scores After Excluding Shared Items"
  )
)

# Save results
write.csv(
  cor_matrix,
  "Table3_reduced_correlations.csv"
)

write.csv(
  p_matrix,
  "Table3_reduced_pvalues.csv"
)

write.csv(
  table3_reduced,
  "Table3_reduced_formatted.csv"
)


write.csv(cor_results_df,"current_subscale_correlations.csv",row.names=FALSE)
write.csv(desc_stats,"item_descriptive_statistics.csv",row.names=FALSE)
}


# ==================== 05_lpa_original ====================
stages[["05_lpa_original"]] <- function(cfg) {
# Run through run_all.R after preparation.

# -------------------------------
# 1) Load packages
# -------------------------------
## Load packages
library(dplyr)
library(tidyr)
library(officer)
library(flextable)


library(ggplot2)

library(tidyLPA)


# PDF device replaces tikzDevice; statistical code unchanged.
library(emmeans)

# -------------------------------
# 2) Data wrangling-use the same completed current data
# -------------------------------

# Keep participants in the same order. Retain ID, but do not use it to form profiles.
if (!file.exists(cfg$imputed_file))
  stop("First run the missForest imputation in script 1.")
dat <- readRDS(cfg$imputed_file)
# Verify that all ideal items have been imputed.

ideal_names <- unlist(
  lapply(1:6, function(j) paste0("d", j, 1:10))
)

stopifnot(
  all(ideal_names %in% names(dat)),
  !anyNA(dat[, ideal_names])
)

if (!"id" %in% names(dat)) stop("The data do not contain an id column.")
a_scores <- paste0("a", 1:3, "_sum")
b_scores <- paste0("b", 1:6, "_sum")
d_scores <- paste0("d", 1:6, "_sum")
set.seed(123)
# Original labels: Sternberg=Very High/Upper Moderate/Lower Moderate/Very Low;
# current=Unsettled/Stable/Autonomous/Traditional; difference=Similar/Intermediate difference/Huge difference.
# Use Class 1, Class 2, etc., because profile numbers can change when models are fitted again.
# The original labels are listed above. Check profile means before reusing these labels.

# -------------------------------
# 3) Sternberg's Love Theory (current)
# -------------------------------
### Generate dataset - Sternberg's love theory (current relationship)

love_tra <- dat[, grep("^a[1-3](10|[1-9])$", names(dat), value = TRUE)]

love_tra$id <- dat$id

# -------------------------------
# 4) ATTEL (current)
#    - Select b1~b6 item sets, impute, compute subscale sums, keep ID
# -------------------------------
### Generate dataset - ATTEL (current relationship)
love_new_imputed <- dat[,grep(c("^b1(10|[1-9])$"), names(dat), value = TRUE)]
love_new_imputed <- cbind(love_new_imputed,dat[,grep(c("^b2(10|[1-9])$"), names(dat), value = TRUE)])
love_new_imputed <- cbind(love_new_imputed,dat[,grep(c("^b3(10|[1-9])$"), names(dat), value = TRUE)])
love_new_imputed <- cbind(love_new_imputed,dat[,grep(c("^b4(10|[1-9])$"), names(dat), value = TRUE)])
love_new_imputed <- cbind(love_new_imputed,dat[,grep(c("^b5(10|[1-9])$"), names(dat), value = TRUE)])
love_new_imputed <- cbind(love_new_imputed,dat[,grep(c("^b6(10|[1-9])$"), names(dat), value = TRUE)])

love_new_merge <- data.frame(
  b1_sum = rowSums(love_new_imputed[, grep("^b1(10|[1-9])$", 
                                           names(love_new_imputed), 
                                           value = TRUE)], na.rm = FALSE),
  b2_sum = rowSums(love_new_imputed[, grep("^b2(10|[1-9])$", 
                                           names(love_new_imputed), 
                                           value = TRUE)], na.rm = FALSE),
  b3_sum = rowSums(love_new_imputed[, grep("^b3(10|[1-9])$", 
                                           names(love_new_imputed), 
                                           value = TRUE)], na.rm = FALSE),
  b4_sum = rowSums(love_new_imputed[, grep("^b4(10|[1-9])$", 
                                           names(love_new_imputed), 
                                           value = TRUE)], na.rm = FALSE),
  b5_sum = rowSums(love_new_imputed[, grep("^b5(10|[1-9])$", 
                                           names(love_new_imputed), 
                                           value = TRUE)], na.rm = FALSE),
  b6_sum = rowSums(love_new_imputed[, grep("^b6(10|[1-9])$", 
                                           names(love_new_imputed), 
                                           value = TRUE)], na.rm = FALSE)
)

love_new_merge$id <- dat$id

# -------------------------------
# 5) ATTEL (ideal)
#    - Select d1~d6 item sets, impute, compute subscale sums, keep ID
# -------------------------------
### Generate dataset - ATTEL (ideal relationship)
love_new_2_imputed <- dat[,grep(c("^d1(10|[1-9])$"), names(dat), value = TRUE)]
love_new_2_imputed <- cbind(love_new_2_imputed,dat[,grep(c("^d2(10|[1-9])$"), names(dat), value = TRUE)])
love_new_2_imputed <- cbind(love_new_2_imputed,dat[,grep(c("^d3(10|[1-9])$"), names(dat), value = TRUE)])
love_new_2_imputed <- cbind(love_new_2_imputed,dat[,grep(c("^d4(10|[1-9])$"), names(dat), value = TRUE)])
love_new_2_imputed <- cbind(love_new_2_imputed,dat[,grep(c("^d5(10|[1-9])$"), names(dat), value = TRUE)])
love_new_2_imputed <- cbind(love_new_2_imputed,dat[,grep(c("^d6(10|[1-9])$"), names(dat), value = TRUE)])
love_new_2_imputed$id <- dat$id

love_new_ideal <- data.frame(
  d1_sum = rowSums(love_new_2_imputed[, grep("^d1(10|[1-9])$", 
                                             names(love_new_2_imputed), 
                                             value = TRUE)], na.rm = FALSE),
  d2_sum = rowSums(love_new_2_imputed[, grep("^d2(10|[1-9])$", 
                                             names(love_new_2_imputed), 
                                             value = TRUE)], na.rm = FALSE),
  d3_sum = rowSums(love_new_2_imputed[, grep("^d3(10|[1-9])$", 
                                             names(love_new_2_imputed), 
                                             value = TRUE)], na.rm = FALSE),
  d4_sum = rowSums(love_new_2_imputed[, grep("^d4(10|[1-9])$", 
                                             names(love_new_2_imputed), 
                                             value = TRUE)], na.rm = FALSE),
  d5_sum = rowSums(love_new_2_imputed[, grep("^d5(10|[1-9])$", 
                                             names(love_new_2_imputed), 
                                             value = TRUE)], na.rm = FALSE),
  d6_sum = rowSums(love_new_2_imputed[, grep("^d6(10|[1-9])$", 
                                             names(love_new_2_imputed), 
                                             value = TRUE)], na.rm = FALSE)
)

love_new_ideal$id <- dat$id

# -------------------------------
# 6) LPA - Sternberg (current)
#    - Fit 2:5 profiles, select 4-class, label for plotting
# -------------------------------
## LPA - Sternberg's theory (current relationship)
love_tra_merge <- data.frame(
  a1_sum = rowSums(dat[, grep("^a1(10|[1-9])$", names(dat), 
                              value = TRUE)], na.rm = FALSE),
  a2_sum = rowSums(dat[, grep("^a2(10|[1-9])$", names(dat), 
                              value = TRUE)], na.rm = FALSE),
  a3_sum = rowSums(dat[, grep("^a3(10|[1-9])$", names(dat), 
                              value = TRUE)], na.rm = FALSE))

love_tra_merge$id <- dat$id # Retain ID for reporting; excluded from profile indicators.

if (anyNA(love_tra_merge)) stop("Some a subscale scores are still missing.")
profiles_all_1 <- love_tra_merge[, a_scores, drop = FALSE] |>
  estimate_profiles(n_profiles = 2:5, models = 1)
profiles_all_1

lpa1 <- profiles_all_1[[3]] # Retain four profiles from the 2:5 comparison; review model fit before treating this as the preferred solution.

love_tra_merge$class<-tidyLPA::get_data(lpa1)$Class

# -------------------------------
# 7) Summaries & plot (Sternberg)
#    - Class-wise means, factor labels, TikZ plot
# -------------------------------
group_means <- love_tra_merge |>
  group_by(class)|>
  summarise(across(matches("^[ab][1-6]_sum$"), ~ mean(.x)), .groups = "drop")

print(group_means)

group_means_long <- group_means %>%
  pivot_longer(
    cols = -class,
    names_to = "item",
    values_to = "mean_score"
  )

group_means_long$item <- factor(group_means_long$item,
                                levels = c("a1_sum", "a2_sum", "a3_sum"),
                                labels = c("Intimacy", "Commitment","Passion"))

group_means_long$class <- factor(group_means_long$class,
                                 levels = 1:4,
                                 labels = paste("Class", 1:4))

### generate plot
pdf("love_profiles_plot_tra.pdf", width = 6, height = 4)

p_lpa <- ggplot(group_means_long, aes(x = item, y = mean_score, color = class, group = class)) +
  geom_line() +
  geom_point() +
  labs(x = "Subdimension", y = "Sum Score", color = "Profile") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p_lpa)
dev.off()

# -------------------------------
# 8) Satisfaction models (Sternberg class)
# -------------------------------
dat$class_tra <- as.factor(love_tra_merge$class)

## predicting satisfaction
#relationship
model_relationship_tra <- lm(Q276 ~ class_tra, data = dat)
emmeans(model_relationship_tra, ~ class_tra) |> summary() 
#partner
model_partner_tra <- lm(Q277 ~ class_tra, data = dat)
emmeans(model_partner_tra, ~ class_tra) |> summary()

dat$class_tra_merge <- as.factor(love_tra_merge$class)

lm(Q276 ~ class_tra_merge, data = dat) |>
  summary()
lm(Q277 ~ class_tra_merge, data = dat) |>
  summary()

# Item labels have already been assigned.

dat$class_tra_merge <- factor(love_tra_merge$class,
                              levels = 1:4,  
                              labels = paste("Class", 1:4))


#relationship
model_relationship_tra <- lm(Q276 ~ class_tra_merge, data = dat)
emmeans(model_relationship_tra, ~ class_tra_merge) |> summary() 
#partner
model_partner_tra <- lm(Q277 ~ class_tra_merge, data = dat)
emmeans(model_partner_tra, ~ class_tra_merge) |> summary()

# -------------------------------
# 9) LPA - ATTEL (current)
#    - Fit 2:5 profiles, choose 4-class, tables, plots, models
# -------------------------------
## LPA-ATTEL (current relationship)
set.seed(123)

if (anyNA(love_new_merge[, b_scores])) stop("Some b subscale scores are still missing.")
profiles_all_2 <- love_new_merge[, b_scores, drop = FALSE] |>
  estimate_profiles(n_profiles = 2:5, models = 1)
profiles_all_2

lpa2 <- profiles_all_2[[3]] # Select the four-profile solution from the two- to five-profile models.
love_new_merge$class<-tidyLPA::get_data(lpa2)$Class

group_means <- love_new_merge |>
  group_by(class)|>
  summarise(across(matches("^[ab][1-6]_sum$"), ~ mean(.x)), .groups = "drop")|>
  round(2)

ft <- flextable(group_means)

doc <- read_docx()
doc <- body_add_par(doc, "group", style = "heading 1")
doc <- body_add_flextable(doc, ft)

print(doc, target = "lpa_new.docx")


group_means_long <- group_means %>%
  pivot_longer(
    cols = -class,
    names_to = "item",
    values_to = "mean_score"
  )

group_means_long$item <- factor(group_means_long$item,
                                levels = c("b1_sum","b2_sum","b3_sum","b4_sum","b5_sum","b6_sum"),
                                labels = c("Dependence","Independence","Constraint","Freedom","Lack of Control", "Control"))

group_means_long$class <- factor(group_means_long$class,
                                 levels = 1:4,  
                                 labels = paste("Class", 1:4))

pdf("love_profiles_plot.pdf", width = 6, height = 4)

p_lpa <- ggplot(group_means_long, aes(x = item, y = mean_score, color = class, group = class)) +
  geom_line() +
  geom_point() +
  labs(x = "Subdimension", y = "Sum Score", color = "Profile") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p_lpa)
dev.off()

p_lpa <- ggplot(group_means_long, aes(x = item, y = mean_score, color = factor(class), 
                             group = class)) +
  geom_line() +
  geom_point() +
  labs(x = "Item", y = "Sum Score", color = "Class") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

love_new_merge$class_label <- factor(love_new_merge$class,
                              levels = 1:4,  
                              labels = paste("Class", 1:4))

dat$class_current <- love_new_merge$class_label

#relationship
model_relationship_current <- lm(Q276 ~ class_current, data = dat)
emmeans(model_relationship_current, ~ class_current) |> summary() 
#partner
model_partner_current <- lm(Q277 ~ class_current, data = dat)
emmeans(model_partner_current, ~ class_current) |> summary()


# -------------------------------
# 10) LPA - ATTEL (difference score)
#     - Compute (ideal - current), fit 3-class, label, plot, models
# -------------------------------
## LPA-ATTEL (difference score)
  # Calculate ideal minus current discrepancy scores.
  love_sub <- love_new_ideal[, d_scores] -
    love_new_merge[, b_scores]
  
  names(love_sub) <- b_scores
  love_sub$id <- dat$id
# Manuscript branch requires completed ideal items and retains every eligible participant.
diff_rows <- which(complete.cases(love_sub[, b_scores]))
stopifnot(length(diff_rows) == nrow(dat))
if (length(diff_rows) < 7L) stop("Too few participants have complete difference scores for this LPA.")
love_sub <- love_sub[diff_rows, , drop = FALSE]
profiles_all_4 <- love_sub[, b_scores, drop = FALSE] |>
  estimate_profiles(n_profiles = 2:5, models = 1)
profiles_all_4

lpa4 <- profiles_all_4[[2]] # Select the three-profile solution from the two- to five-profile models.

love_sub$class<-tidyLPA::get_data(lpa4)$Class

group_means <- love_sub |>
  group_by(class)|>
  summarise(across(matches("^[ab][1-6]_sum$"), ~ mean(.x)), .groups = "drop")

print(group_means)

group_means_long <- group_means %>%
  pivot_longer(
    cols = -class,
    names_to = "item",
    values_to = "mean_score"
  )

group_means_long$item <- factor(group_means_long$item,
                                levels = c("b1_sum","b2_sum","b3_sum","b4_sum","b5_sum","b6_sum"),
                                labels = c("Dependence","Independence","Constraint","Freedom","Lack of Control", "Control"))

group_means_long$class <- factor(group_means_long$class,
                                 levels = 1:3, 
                                 labels = paste("Class", 1:3))

pdf("love_profiles_plot_diff.pdf", width = 6, height = 4)

p_lpa <- ggplot(group_means_long, aes(x = item, y = mean_score, color = class, group = class)) +
  geom_line() +
  geom_point() +
  labs(x = "Subdimension", y = "Ideal - Current (sum score)", color = "Profile") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p_lpa)
dev.off()

love_sub$class_label <- factor(love_sub$class,
                              levels = 1:3,  
                              labels = paste("Class", 1:3))

dat$class_sub <- factor(rep(NA_character_, nrow(dat)), levels = levels(love_sub$class_label))
dat$class_sub[diff_rows] <- love_sub$class_label

#relationship
model_relationship_diff <- lm(Q276 ~ class_sub, data = dat)
emmeans(model_relationship_diff, ~ class_sub) |> summary() 
#partner
model_partner_diff <- lm(Q277 ~ class_sub, data = dat)
emmeans(model_partner_diff, ~ class_sub) |> summary() 

# Save the data, profile assignments, and fitted models for later use.
saveRDS(list(data = dat, traditional = love_tra_merge, current = love_new_merge,
             difference = love_sub, fits_traditional = profiles_all_1,
             fits_current = profiles_all_2, fits_difference = profiles_all_4),
        "LPA_results.rds")
write.csv(data.frame(Analysis="Discrepancy LPA and satisfaction",Status="COMPLETE_REQUIRES_NUMERIC_COMPARISON",
 Eligible_N=nrow(dat),Complete_ideal_N=nrow(dat)),"discrepancy_status.csv",row.names=FALSE)
}


# ==================== 07_reporting ====================
stages[["07_reporting"]] <- function(cfg) {
# Additional exports only: no changes to fitted models or scoring.
dat <- readRDS(cfg$imputed_file)
raw <- readRDS(cfg$raw_file)
write_table(data.frame(Variable=names(raw),N=nrow(raw),Missing_before=colSums(is.na(raw)),
  Missing_after=colSums(is.na(dat[names(raw)]))),"missingness.csv")
write_table(data.frame(N=nrow(dat),Unique_ID=length(unique(dat[[cfg$id]])),
  Q276_observed=sum(!is.na(dat$Q276)),Q277_observed=sum(!is.na(dat$Q277))),"sample_counts.csv")
for (v in c("Q267","Q268","Q275")) write_table(as.data.frame(table(raw[[v]],useNA="ifany")),paste0(v,"_demographics.csv"))
write_table(data.frame(N=sum(!is.na(raw$Q265)),Mean=mean(raw$Q265,na.rm=TRUE),SD=sd(raw$Q265,na.rm=TRUE),
 Min=min(raw$Q265,na.rm=TRUE),Max=max(raw$Q265,na.rm=TRUE)),"age_summary.csv")
groups <- c(item_groups("a",3), item_groups("b",6), list(TTELS_total=unlist(item_groups("b",6))))
reli <- lapply(names(groups),function(nm) {
 a <- psych::alpha(dat[groups[[nm]]],check.keys=FALSE,warnings=FALSE)
 write_table(cbind(Item=rownames(a$alpha.drop),a$alpha.drop),paste0(nm,"_alpha_drop.csv"))
 cbind(Scale=nm,N=nrow(dat),Items=length(groups[[nm]]),a$total)
})
write_table(do.call(rbind,reli),"reliability_all_scales.csv")
path <- file.path(cfg$output_dir,"05_lpa_original","LPA_results.rds")
if (!file.exists(path)) stop("Original LPA results unavailable: reporting requires successful 05_lpa_original.")
x <- readRDS(path)
stopifnot(!is.null(x$difference), nrow(x$difference) == nrow(dat))
for (block in c("traditional","current","difference")) {
 fits <- x[[switch(block,traditional="fits_traditional",current="fits_current",difference="fits_difference")]]
 write_table(as.data.frame(tidyLPA::get_fit(fits)),paste0(block,"_model_fit.csv"))
 z <- x[[block]]; cls <- z$class
 ids <- match(z$id,x$data$id)
 stopifnot(!anyNA(ids),!anyDuplicated(z$id))
 write_table(data.frame(ID=z$id,Class=cls),paste0(block,"_assignments.csv"))
 indicators <- grep("_sum$",names(z),value=TRUE)
 means <- aggregate(z[indicators],list(Class=cls),mean)
 write_table(means,paste0(block,"_profile_means",if(block=="difference") "_ideal_minus_current" else "",".csv"))
 write_table(as.data.frame(table(cls)),paste0(block,"_class_counts.csv"))
 for (y in cfg$outcomes) {
  d <- data.frame(Y=x$data[[y]][ids],Class=factor(cls)); d <- d[complete.cases(d),]
  fit <- lm(Y~Class,d); sm <- summary(fit); fs <- sm$fstatistic
  write_table(data.frame(Outcome=y,N=nobs(fit),R2=sm$r.squared,F=unname(fs[1]),df1=unname(fs[2]),df2=unname(fs[3]),
   p=pf(fs[1],fs[2],fs[3],lower.tail=FALSE)),paste0(block,"_",y,"_omnibus.csv"))
  em <- emmeans::emmeans(fit,~Class)
  write_table(as.data.frame(summary(em,infer=c(TRUE,TRUE))),paste0(block,"_",y,"_EMM.csv"))
  write_table(as.data.frame(summary(pairs(em,adjust="tukey"))),paste0(block,"_",y,"_Tukey.csv"))
 }
}
writeLines("OLS/EMM/Tukey results condition on modal class assignments; no correction for classification uncertainty. Difference profile means use ideal minus current. Class numbers have no fixed substantive labels.","REPORTING_NOTES.txt")
}


# ==================== 01_profile_revised ====================
stages[["01_profile_revised"]] <- function(cfg) {
# Revised script 1: original profile, composite and orientation analyses retained.
# This script CONSUMES completed data; it does not prepare or impute raw data.
if (!exists("cfg")) stop("Use run_all.R so input paths and stage isolation are configured.")
require_packages(c("dplyr", "tidyr", "ggplot2", "scales"))
validate_data(readRDS(cfg$imputed_file), cfg)
# INTERNAL ID below is a row index, not participant identity; original row order is fixed.

# Revised scoring: six 10-item sums; profile marginal and decomposition means retained.
# Input: analysis_data_imputed.rds in the working directory.

# ============================================================
# 3 x 2 Multivariate Profile Framework
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)

set.seed(cfg$seed)

dat <- readRDS(cfg$imputed_file)

output_dir <- file.path(cfg$output_dir, "Profile_Framework_Results")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

dir.create(
  output_dir,
  showWarnings = FALSE
)

B <- cfg$legacy_bootstrap


# ============================================================
# 1. Construct six behavioral composites
# ============================================================

item_groups <- list(
  Independence   = paste0("b2", 1:10),
  Dependence     = paste0("b1", 1:10),
  Freedom        = paste0("b4", 1:10),
  Constraints    = paste0("b3", 1:10),
  Control        = paste0("b6", 1:10),
  Lack_of_control = paste0("b5", 1:10)
)

required_items <- unlist(item_groups)

stopifnot(
  all(required_items %in% names(dat)),
  all(sapply(dat[required_items], is.numeric))
)

scores <- as.data.frame(
  lapply(
    item_groups,
    function(items) {
      rowSums(dat[, items, drop = FALSE], na.rm = FALSE)
    }
  )
)

scores$ID <- seq_len(nrow(scores))

subelements <- names(item_groups)

scores <- scores[
  complete.cases(scores[, subelements]),
]

print(summary(scores))

write.csv(
  scores,
  file.path(output_dir, "behavioral_scores.csv"),
  row.names = FALSE
)


# ============================================================
# 2. Descriptive statistics
# ============================================================

descriptive_results <- scores |>
  pivot_longer(
    cols = all_of(subelements),
    names_to = "Subelement",
    values_to = "Score"
  ) |>
  group_by(Subelement) |>
  summarise(
    N = n(),
    Mean = mean(Score),
    SD = sd(Score),
    SE = SD / sqrt(N),
    Lower = Mean - qt(.975, N - 1) * SE,
    Upper = Mean + qt(.975, N - 1) * SE,
    .groups = "drop"
  )

print(descriptive_results)

score_correlations <- cor(
  scores[, subelements]
)

print(round(score_correlations, 3))

write.csv(
  descriptive_results,
  file.path(output_dir, "descriptive_results.csv"),
  row.names = FALSE
)

write.csv(
  score_correlations,
  file.path(output_dir, "score_correlations.csv")
)


# ============================================================
# 3. Construct the 3 x 2 profile
# ============================================================

make_profile <- function(x) {
  
  x <- as.data.frame(x)
  
  names(x) <- subelements
  
  x |>
    mutate(
      
      # Overall level
      
      Level = rowMeans(
        across(all_of(subelements))
      ),
      
      # Domain marginal means on the 10-item sum-score metric
      
      Intimacy =
        (Independence + Dependence) / 2,
      
      Commitment =
        (Freedom + Constraints) / 2,
      
      Passion =
        (Control + Lack_of_control) / 2,
      
      # Orientation marginal means on the 10-item sum-score metric
      
      
      Giving =
        (Dependence + Constraints + Lack_of_control) / 3,
      
      Receiving =
        (Independence + Freedom + Control) / 3,
      
      # Independent domain contrasts
      
      Domain_IC = Intimacy - Commitment,
      
      Domain_IP = Intimacy - Passion,
      
      # Orientation contrast
      
      Orientation = Giving - Receiving,
      
      # Domain-specific orientation contrasts
      
      Intimacy_difference =
        Dependence - Independence,
      
      Commitment_difference =
        Constraints - Freedom,
      
      Passion_difference =
        Lack_of_control - Control,
      # Interaction contrasts
      
      Interaction_IC =
        Intimacy_difference -
        Commitment_difference,
      
      Interaction_IP =
        Intimacy_difference -
        Passion_difference
    )
}

profile <- make_profile(
  scores[, subelements]
)

profile$ID <- scores$ID

write.csv(
  profile,
  file.path(output_dir, "profile_scores.csv"),
  row.names = FALSE
)


# ============================================================
# 4. Plot the average behavioral profile
# ============================================================

profile_long <- profile |>
  select(ID, all_of(subelements)) |>
  pivot_longer(
    cols = all_of(subelements),
    names_to = "Subelement",
    values_to = "Score"
  ) |>
  mutate(
    
    Domain = case_when(
      Subelement %in%
        c("Independence", "Dependence") ~ "Intimacy",
      
      Subelement %in%
        c("Freedom", "Constraints") ~ "Commitment",
      
      TRUE ~ "Passion"
    ),
    
    Orientation = ifelse(
      Subelement %in%
        c("Dependence", "Constraints", "Lack_of_control"),
      "Giving",
      "Receiving"
    ),
    
    Orientation = factor(
      Orientation,
      levels = c("Giving", "Receiving")
    ),
  )

mean_profile <- profile_long |>
  group_by(Domain, Orientation) |>
  summarise(
    N = n(),
    Mean = mean(Score),
    SE = sd(Score) / sqrt(N),
    Lower = Mean - qt(.975, N - 1) * SE,
    Upper = Mean + qt(.975, N - 1) * SE,
    .groups = "drop"
  )

p1 <- ggplot(
  mean_profile,
  aes(
    x = Domain,
    y = Mean,
    group = Orientation,
    linetype = Orientation,
    shape = Orientation
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = Lower, ymax = Upper),
    width = 0.08,
    linewidth = 0.6
  ) +
  scale_linetype_manual(
    values = c("solid", "dashed")
  ) +
  scale_shape_manual(
    values = c(16, 17)
  ) +
  scale_y_continuous(
    breaks = seq(10, 70, by = 10),
    limits = c(10, 70)
  ) +
  labs(
    x = "Love element",
    y = "Mean expressive sub-element sum score",
    linetype = "Orientation",
    shape = "Orientation"
  ) +
  theme_classic(base_size = 13) +
  theme(
    legend.position = "bottom"
  )

print(p1)

ggsave(
  file.path(output_dir, "mean_profile.pdf"),
  plot = p1,
  width = 7,
  height = 4.5
)


# ============================================================
# 5. Multivariate hypothesis testing
# ============================================================

# One-sample Hotelling's T-squared test

hotelling_test <- function(x) {
  
  x <- as.matrix(x)
  
  x <- x[complete.cases(x), , drop = FALSE]
  
  n <- nrow(x)
  p <- ncol(x)
  
  stopifnot(n > p)
  
  m <- colMeans(x)
  S <- cov(x)
  if (qr(S)$rank < p) stop("Hotelling test covariance is singular; inspect redundant/constant contrasts.")
  
  T2 <- as.numeric(
    n * t(m) %*% solve(S, m)
  )
  
  F_value <- (n - p) /
    (p * (n - 1)) * T2
  
  data.frame(
    N = n,
    T2 = T2,
    F = F_value,
    df1 = p,
    df2 = n - p,
    p_value = pf(
      F_value,
      p,
      n - p,
      lower.tail = FALSE
    )
  )
}

test_groups <- list(
  
  Domain = c(
    "Domain_IC",
    "Domain_IP"
  ),
  
  Orientation = "Orientation",
  
  Interaction = c(
    "Interaction_IC",
    "Interaction_IP"
  )
)

multivariate_tests <- bind_rows(
  lapply(
    names(test_groups),
    function(effect) {
      
      result <- hotelling_test(
        profile[, test_groups[[effect]],
                drop = FALSE]
      )
      
      result$Effect <- effect
      
      result
    }
  )
) |>
  select(Effect, everything()) |>
  mutate(
    p_Holm = p.adjust(
      p_value,
      method = "holm"
    )
  )

print(multivariate_tests)

write.csv(
  multivariate_tests,
  file.path(output_dir, "multivariate_tests.csv"),
  row.names = FALSE
)


# Follow-up contrast tests

contrast_names <- c(
  "Domain_IC",
  "Domain_IP",
  "Orientation",
  "Intimacy_difference",
  "Commitment_difference",
  "Passion_difference",
  "Interaction_IC",
  "Interaction_IP"
)

contrast_tests <- bind_rows(
  lapply(
    contrast_names,
    function(v) {
      
      x <- profile[[v]]
      
      test <- t.test(x, mu = 0)
      
      data.frame(
        Contrast = v,
        Mean = mean(x),
        SD = sd(x),
        Cohen_dz = mean(x) / sd(x),
        t = unname(test$statistic),
        df = unname(test$parameter),
        p_value = test$p.value,
        Lower = test$conf.int[1],
        Upper = test$conf.int[2]
      )
    }
  )
) |>
  mutate(
    p_Holm = p.adjust(
      p_value,
      method = "holm"
    )
  )

print(contrast_tests)

write.csv(
  contrast_tests,
  file.path(output_dir, "contrast_tests.csv"),
  row.names = FALSE
)

# Publication-ready contrast table

contrast_labels <- c(
  Domain_IC = "Intimacy - Commitment",
  Domain_IP = "Intimacy - Passion",
  Orientation = "Giving - Receiving",
  Intimacy_difference = "Giving - Receiving (Intimacy)",
  Commitment_difference = "Giving - Receiving (Commitment)",
  Passion_difference = "Giving - Receiving (Passion)",
  Interaction_IC = "Orientation difference: Intimacy - Commitment",
  Interaction_IP = "Orientation difference: Intimacy - Passion"
)

contrast_publication <- contrast_tests |>
  mutate(
    Effect = case_when(
      Contrast %in% c("Domain_IC", "Domain_IP") ~
        "Love elements",
      
      Contrast %in% c(
        "Orientation",
        "Intimacy_difference",
        "Commitment_difference",
        "Passion_difference"
      ) ~ "Orientation",
      
      TRUE ~ "Interaction"
    ),
    
    Comparison = unname(contrast_labels[Contrast]),
    
    CI = sprintf("[%.3f, %.3f]", Lower, Upper),
    
    p_adjusted = ifelse(
      p_Holm < .001,
      "< .001",
      sprintf("%.3f", p_Holm)
    )
  ) |>
  transmute(
    Effect,
    Comparison,
    Mean_difference = round(Mean, 3),
    CI_95 = CI,
    Cohen_dz = round(Cohen_dz, 3),
    t = round(t, 3),
    df,
    p_Holm = p_adjusted
  )

print(contrast_publication)

write.csv(
  contrast_publication,
  file.path(output_dir, "contrast_publication_table.csv"),
  row.names = FALSE
)
# Forest plot of individual contrasts

contrast_plot_data <- contrast_tests |>
  mutate(
    Comparison = unname(contrast_labels[Contrast]),
    
    Comparison = factor(
      Comparison,
      levels = rev(unname(contrast_labels))
    ),
    
    Significant = ifelse(
      p_Holm < .05,
      "Significant",
      "Not significant"
    )
  )

p_contrast <- ggplot(
  contrast_plot_data,
  aes(x = Mean, y = Comparison)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_errorbar(
    aes(xmin = Lower, xmax = Upper),
    orientation = "y",
    width = 0.15,
    linewidth = 0.7
  ) +
  geom_point(
    aes(shape = Significant),
    size = 3
  ) +
  scale_shape_manual(
    values = c(
      "Significant" = 16,
      "Not significant" = 1
    )
  ) +
  labs(
    x = "Mean within-person contrast (95% CI)",
    y = NULL,
    shape = "Holm-adjusted test"
  ) +
  theme_classic(base_size = 12) +
  theme(
    legend.position = "bottom"
  )

print(p_contrast)

ggsave(
  file.path(output_dir, "individual_contrasts.pdf"),
  plot = p_contrast,
  width = 9,
  height = 5
)

# ============================================================
# 6. Individual profile decomposition
# ============================================================

decompose_profile <- function(x) {
  
  x <- as.matrix(x)
  
  # Overall level
  
  level <- rowMeans(x)
  
  # Domain means
  
  intimacy <- rowMeans(x[, c(1, 2)])
  commitment <- rowMeans(x[, c(3, 4)])
  passion <- rowMeans(x[, c(5, 6)])
  
  # Orientation means
  
  # Canonical order alternates Receiving, Giving within each domain.
  giving <- rowMeans(x[, c(2, 4, 6), drop = FALSE])
  receiving <- rowMeans(x[, c(1, 3, 5), drop = FALSE])
  
  # Total within-person variation
  
  total_SS <- rowSums(
    (x - level)^2
  )
  
  # Domain variation
  
  domain_SS <- 2 * (
    (intimacy - level)^2 +
      (commitment - level)^2 +
      (passion - level)^2
  )
  
  # Orientation variation
  
  orientation_SS <- 3 * (
    (giving - level)^2 +
      (receiving - level)^2
  )
  
  # Interaction variation
  
  interaction_SS <- pmax(
    0,
    total_SS -
      domain_SS -
      orientation_SS
  )
  
  # Proportion of profile variation
  
  data.frame(
    Total_SS = total_SS,
    
    Domain_SS = domain_SS,
    
    Orientation_SS = orientation_SS,
    
    Interaction_SS = interaction_SS,
    
    Domain = ifelse(
      total_SS > 1e-12,
      domain_SS / total_SS,
      NA_real_
    ),
    
    Orientation = ifelse(
      total_SS > 1e-12,
      orientation_SS / total_SS,
      NA_real_
    ),
    
    Interaction = ifelse(
      total_SS > 1e-12,
      interaction_SS / total_SS,
      NA_real_
    ),
    
    Combined = ifelse(
      total_SS > 1e-12,
      (domain_SS + orientation_SS) /
        total_SS,
      NA_real_
    )
  )
}

decomposition <- decompose_profile(
  scores[, subelements]
)

decomposition$ID <- scores$ID

print(head(decomposition))


# Bootstrap confidence intervals

bootstrap_mean <- function(x, B = 2000) {
  
  x <- x[is.finite(x)]
  
  estimates <- replicate(
    B,
    mean(
      sample(
        x,
        size = length(x),
        replace = TRUE
      )
    )
  )
  
  data.frame(
    N = length(x),
    Mean = mean(x),
    Median = median(x),
    Lower = unname(
      quantile(estimates, .025)
    ),
    Upper = unname(
      quantile(estimates, .975)
    )
  )
}

components <- c(
  "Domain",
  "Orientation",
  "Interaction",
  "Combined"
)

decomposition_summary <- bind_rows(
  lapply(
    components,
    function(v) {
      
      result <- bootstrap_mean(
        decomposition[[v]],
        B = B
      )
      
      result$Component <- v
      
      result
    }
  )
) |>
  select(Component, everything())

print(decomposition_summary)

write.csv(
  decomposition,
  file.path(output_dir, "individual_decomposition.csv"),
  row.names = FALSE
)

write.csv(
  decomposition_summary,
  file.path(output_dir, "decomposition_summary.csv"),
  row.names = FALSE
)


# Pooled sum-of-squares decomposition

pooled_decomposition <- data.frame(
  Component = c(
    "Domain",
    "Orientation",
    "Interaction"
  ),
  
  Proportion = c(
    sum(decomposition$Domain_SS),
    sum(decomposition$Orientation_SS),
    sum(decomposition$Interaction_SS)
  ) / sum(decomposition$Total_SS)
)

print(pooled_decomposition)

write.csv(
  pooled_decomposition,
  file.path(output_dir, "pooled_decomposition.csv"),
  row.names = FALSE
)


# Plot decomposition

# Plot profile decomposition

decomposition_plot_data <- decomposition_summary |>
  mutate(
    Component = factor(
      Component,
      levels = c(
        "Domain",
        "Orientation",
        "Interaction",
        "Combined"
      ),
      labels = c(
        "Love elements",
        "Orientation",
        "Interaction",
        "Combined main effects"
      )
    )
  )

p2 <- ggplot(
  decomposition_plot_data,
  aes(x = Component, y = Mean)
) +
  geom_col(
    width = 0.6,
    fill = "grey65",
    color = "black"
  ) +
  geom_errorbar(
    aes(ymin = Lower, ymax = Upper),
    width = 0.12
  ) +
  geom_text(
    aes(
      y = Upper + 0.035,
      label = sprintf("%.1f%%", Mean * 100)
    ),
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::label_percent(),
    limits = c(0, 1)
  ) +
  labs(
    x = NULL,
    y = "Proportion of within-person variation"
  ) +
  theme_classic(base_size = 12)

print(p2)

ggsave(
  file.path(output_dir, "profile_decomposition.pdf"),
  plot = p2,
  width = 8,
  height = 4.5
)


# ============================================================
# 10. Alternative classification comparison
# ============================================================

# Enumerate all 60 distinct 3 x 2 classifications.
# Row order and global column reversal are ignored.

permutations3 <- rbind(
  c(1, 2, 3),
  c(1, 3, 2),
  c(2, 1, 3),
  c(2, 3, 1),
  c(3, 1, 2),
  c(3, 2, 1)
)

giving_sets <- combn(
  1:6,
  3,
  simplify = FALSE
)

# Remove equivalent global column reversals.

giving_sets <- Filter(
  function(x) 1 %in% x,
  giving_sets
)

layouts <- list()

layout_id <- 1

for (giving in giving_sets) {
  
  receiving <- setdiff(
    1:6,
    giving
  )
  
  for (p in seq_len(nrow(permutations3))) {
    
    receiving_ordered <- receiving[
      permutations3[p, ]
    ]
    
    layout <- as.vector(
      rbind(
        giving,
        receiving_ordered
      )
    )
    
    layouts[[layout_id]] <- layout
    
    layout_id <- layout_id + 1
  }
}

stopifnot(length(layouts) == 60)

# Original theoretical classification

theory_layout <- 1:6
stopifnot(sum(vapply(layouts, function(x) identical(as.integer(x), theory_layout),
                     logical(1))) == 1L)

layout_results <- list()



for (j in seq_along(layouts)) {
  
  layout <- layouts[[j]]
  
  reordered_scores <- scores[
    , subelements[layout],
    drop = FALSE
  ]
  
  dec <- decompose_profile(
    reordered_scores
  )
  
  is_theory <- identical(
    as.integer(layout),
    theory_layout
  )
  
  layout_results[[j]] <- data.frame(
    
    Layout = j,
    
    Theoretical = is_theory,
    
    Row1 = paste(
      subelements[layout[1:2]],
      collapse = " / "
    ),
    
    Row2 = paste(
      subelements[layout[3:4]],
      collapse = " / "
    ),
    
    Row3 = paste(
      subelements[layout[5:6]],
      collapse = " / "
    ),
    
    Domain = mean(
      dec$Domain,
      na.rm = TRUE
    ),
    
    Orientation = mean(
      dec$Orientation,
      na.rm = TRUE
    ),
    
    Interaction = mean(
      dec$Interaction,
      na.rm = TRUE
    ),
    
    Combined = mean(
      dec$Combined,
      na.rm = TRUE
    )
  )
  
}

classification_table <- bind_rows(
  layout_results
) |>
  mutate(
    Domain_rank = min_rank(
      desc(round(Domain, 10))
    ),
    
    Orientation_rank = min_rank(
      desc(round(Orientation, 10))
    ),
    
    Combined_rank = min_rank(
      desc(round(Combined, 10))
    )
  )

theoretical_classification <- classification_table |>
  filter(Theoretical)

print(theoretical_classification)

write.csv(
  classification_table,
  file.path(output_dir, "alternative_classifications.csv"),
  row.names = FALSE
)

# Plot theoretical classification against alternatives

p3 <- ggplot(
  classification_table,
  aes(x = Combined)
) +
  geom_histogram(
    bins = 15,
    fill = "grey75",
    color = "white"
  ) +
  geom_vline(
    xintercept =
      theoretical_classification$Combined,
    color = "red",
    linewidth = 1,
    linetype = "dashed"
  ) +
  scale_x_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    x = "Proportion of profile variation preserved",
    y = "Number of classifications"
  ) +
  theme_classic(base_size = 13)

print(p3)

ggsave(
  file.path(output_dir, "alternative_classifications.pdf"),
  p3,
  width = 7,
  height = 4.5
)


# ============================================================
# 11. Scoring sensitivity
# ============================================================

# Compare raw and standardized equal-weighted scores.

stopifnot(
  all(
    sapply(
      scores[, subelements],
      sd
    ) > 0
  )
)

standardized_scores <- as.data.frame(
  scale(scores[, subelements])
)

standardized_decomposition <- decompose_profile(
  standardized_scores
)

sensitivity_table <- data.frame(
  
  Component = components,
  
  Raw = sapply(
    components,
    function(v) {
      mean(
        decomposition[[v]],
        na.rm = TRUE
      )
    }
  ),
  
  Standardized = sapply(
    components,
    function(v) {
      mean(
        standardized_decomposition[[v]],
        na.rm = TRUE
      )
    }
  )
)

print(sensitivity_table)

write.csv(
  sensitivity_table,
  file.path(output_dir, "scoring_sensitivity.csv"),
  row.names = FALSE
)


# ============================================================
# 12. Alternative classifications using standardized scores
# ============================================================

standardized_layout_results <- bind_rows(
  lapply(
    seq_along(layouts),
    function(j) {
      
      layout <- layouts[[j]]
      
      dec <- decompose_profile(
        standardized_scores[, layout]
      )
      
      data.frame(
        Layout = j,
        
        Theoretical = identical(
          as.integer(layout),
          theory_layout
        ),
        
        Domain = mean(
          dec$Domain,
          na.rm = TRUE
        ),
        
        Orientation = mean(
          dec$Orientation,
          na.rm = TRUE
        ),
        
        Combined = mean(
          dec$Combined,
          na.rm = TRUE
        )
      )
    }
  )
) |>
  mutate(
    Domain_rank = min_rank(
      desc(round(Domain, 10))
    ),
    
    Orientation_rank = min_rank(
      desc(round(Orientation, 10))
    ),
    
    Combined_rank = min_rank(
      desc(round(Combined, 10))
    )
  )

print(
  standardized_layout_results |>
    filter(Theoretical)
)

write.csv(
  standardized_layout_results,
  file.path(
    output_dir,
    "standardized_classifications.csv"
  ),
  row.names = FALSE
)


# Identify unique domain and orientation partitions

get_domain_key <- function(layout) {
  
  pairs <- split(layout, rep(1:3, each = 2))
  
  pair_keys <- vapply(
    pairs,
    function(x) paste(sort(x), collapse = "-"),
    character(1)
  )
  
  paste(sort(pair_keys), collapse = "|")
}

get_orientation_key <- function(layout) {
  
  group1 <- sort(layout[c(1, 3, 5)])
  group2 <- sort(layout[c(2, 4, 6)])
  
  paste(
    sort(c(
      paste(group1, collapse = "-"),
      paste(group2, collapse = "-")
    )),
    collapse = "|"
  )
}

layout_keys <- data.frame(
  Layout = seq_along(layouts),
  
  Domain_key = vapply(
    layouts,
    get_domain_key,
    character(1)
  ),
  
  Orientation_key = vapply(
    layouts,
    get_orientation_key,
    character(1)
  )
)

classification_unique <- classification_table |>
  left_join(layout_keys, by = "Layout") |>
  arrange(desc(Theoretical))

domain_comparison <- classification_unique |>
  distinct(Domain_key, .keep_all = TRUE) |>
  transmute(
    Component = "Love elements",
    Theoretical,
    Proportion = Domain
  )

orientation_comparison <- classification_unique |>
  distinct(Orientation_key, .keep_all = TRUE) |>
  transmute(
    Component = "Orientation",
    Theoretical,
    Proportion = Orientation
  )

combined_comparison <- classification_unique |>
  transmute(
    Component = "Combined",
    Theoretical,
    Proportion = Combined
  )

classification_plot_data <- bind_rows(
  domain_comparison,
  orientation_comparison,
  combined_comparison
) |>
  group_by(Component) |>
  mutate(
    Rank = min_rank(desc(round(Proportion, 10))),
    Total = n()
  ) |>
  ungroup() |>
  mutate(
    Component = factor(
      Component,
      levels = c(
        "Love elements",
        "Orientation",
        "Combined"
      )
    )
  )

stopifnot(
  nrow(domain_comparison) == 15,
  nrow(orientation_comparison) == 10,
  nrow(combined_comparison) == 60,
  n_distinct(paste(layout_keys$Domain_key, layout_keys$Orientation_key)) == 60,
  sum(domain_comparison$Theoretical) == 1,
  sum(orientation_comparison$Theoretical) == 1,
  sum(combined_comparison$Theoretical) == 1
)

theoretical_ranks <- classification_plot_data |>
  filter(Theoretical)

print(theoretical_ranks)

write.csv(
  theoretical_ranks,
  file.path(output_dir, "unique_classification_ranks.csv"),
  row.names = FALSE
)

p_classification <- ggplot(
  classification_plot_data,
  aes(x = Rank, y = Proportion)
) +
  geom_point(
    color = "grey60",
    size = 2
  ) +
  geom_point(
    data = theoretical_ranks,
    color = "firebrick",
    size = 3.5
  ) +
  geom_text(
    data = theoretical_ranks,
    aes(
      label = paste0(Rank, "/", Total)
    ),
    color = "firebrick",
    vjust = -1.2,
    size = 3.5
  ) +
  facet_wrap(
    ~ Component,
    scales = "free_x",
    nrow = 1
  ) +
  scale_y_continuous(
    labels = scales::label_percent(),
    limits = c(0, 1)
  ) +
  labs(
    x = "Classification rank",
    y = "Proportion of within-person variation"
  ) +
  theme_classic(base_size = 12)

print(p_classification)

ggsave(
  file.path(output_dir, "alternative_classification_components.pdf"),
  plot = p_classification,
  width = 10,
  height = 4
)
# ============================================================
# Raw and standardized scoring comparison figures
# ============================================================

sensitivity_plot_data <- sensitivity_table |>
  pivot_longer(c(Raw, Standardized), names_to = "Scoring", values_to = "Proportion")
p_sensitivity <- ggplot(sensitivity_plot_data,
                        aes(Component, Proportion, fill = Scoring)) +
  geom_col(position = "dodge", width = 0.7) +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(x = NULL, y = "Mean proportion of within-person variation") +
  theme_classic(base_size = 12) + theme(legend.position = "bottom")
print(p_sensitivity)
ggsave(file.path(output_dir, "raw_vs_standardized_decomposition.pdf"),
       p_sensitivity, width = 8, height = 4.5)

# Unique partitions are ranked separately for each scoring method.
# Ties share the minimum rank after rounding to ten decimal places.
unique_component_ranks <- function(tab) {
  keyed <- tab |> left_join(layout_keys, by = "Layout") |> arrange(desc(Theoretical))
  bind_rows(
    keyed |> distinct(Domain_key, .keep_all = TRUE) |>
      transmute(Component = "Love elements", Theoretical, Proportion = Domain),
    keyed |> distinct(Orientation_key, .keep_all = TRUE) |>
      transmute(Component = "Orientation", Theoretical, Proportion = Orientation),
    keyed |> transmute(Component = "Combined", Theoretical, Proportion = Combined)
  ) |>
    group_by(Component) |>
    mutate(Rank = min_rank(desc(round(Proportion, 10))), Total = n()) |>
    ungroup()
}
scoring_rank_data <- bind_rows(
  Raw = unique_component_ranks(classification_table),
  Standardized = unique_component_ranks(standardized_layout_results),
  .id = "Scoring"
)
write.csv(scoring_rank_data |> filter(Theoretical),
          file.path(output_dir, "unique_classification_ranks_by_scoring.csv"),
          row.names = FALSE)
p_scoring_ranks <- ggplot(scoring_rank_data, aes(Rank, Proportion)) +
  geom_point(color = "grey65") +
  geom_point(data = scoring_rank_data |> filter(Theoretical), color = "firebrick", size = 3) +
  facet_grid(Scoring ~ Component, scales = "free_x") +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(x = "Rank among unique classifications", y = "Proportion of within-person variation") +
  theme_classic(base_size = 12)
print(p_scoring_ranks)
ggsave(file.path(output_dir, "raw_vs_standardized_classification_ranks.pdf"),
       p_scoring_ranks, width = 10, height = 7)


saveRDS(list(scores=scores,profile=profile,multivariate_tests=multivariate_tests,
 decomposition=decomposition,decomposition_summary=decomposition_summary,
 classification_table=classification_table,standardized_layout_results=standardized_layout_results,
 scoring_rank_data=scoring_rank_data),file.path(output_dir,"profile_results.rds"))
}


# ==================== 02_weight_sensitivity ====================
stages[["02_weight_sensitivity"]] <- function(cfg) {
library(dplyr)
library(tidyr)
library(ggplot2)

set.seed(cfg$seed)

dat <- readRDS(cfg$imputed_file)

B <- cfg$composite_repetitions

output_dir <- file.path(cfg$output_dir, "Weight_Sensitivity_Results")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(output_dir, showWarnings = FALSE)


# ============================================================
# 1. Theoretical item classification
# ============================================================

item_groups <- list(
  Dependence      = paste0("b1", 1:10),
  Independence    = paste0("b2", 1:10),
  Constraints     = paste0("b3", 1:10),
  Freedom         = paste0("b4", 1:10),
  Lack_of_control = paste0("b5", 1:10),
  Control         = paste0("b6", 1:10)
)

all_items <- unlist(item_groups, use.names = FALSE)

stopifnot(all(all_items %in% names(dat)))
stopifnot(all(sapply(dat[, all_items], is.numeric)))
stopifnot(!anyNA(dat[, all_items]))

# Calculate equal-weighted composites

get_scores <- function(groups) {
  
  as.data.frame(
    lapply(groups, function(items) {
      rowSums(dat[, items, drop = FALSE])
    })
  )
  
}

scores <- get_scores(item_groups)

# ============================================================
# 4. Profile decomposition
# ============================================================

decompose_profile <- function(s) {
  
  giving <- as.matrix(
    s[, c("Dependence",
          "Constraints",
          "Lack_of_control")]
  )
  
  receiving <- as.matrix(
    s[, c("Independence",
          "Freedom",
          "Control")]
  )
  
  x <- cbind(giving, receiving)
  
  level <- rowMeans(x)
  
  domain_means <- (giving + receiving) / 2
  
  orientation_means <- cbind(
    rowMeans(giving),
    rowMeans(receiving)
  )
  
  total_ss <- rowSums((x - level)^2)
  
  domain_ss <- 2 * rowSums(
    (domain_means - level)^2
  )
  
  orientation_ss <- 3 * rowSums(
    (orientation_means - level)^2
  )
  
  interaction_ss <- pmax(
    0,
    total_ss - domain_ss - orientation_ss
  )
  
  valid <- total_ss > 1e-12
  
  c(
    Domain = mean(
      domain_ss[valid] / total_ss[valid]
    ),
    Orientation = mean(
      orientation_ss[valid] / total_ss[valid]
    ),
    Interaction = mean(
      interaction_ss[valid] / total_ss[valid]
    ),
    Combined = mean(
      (domain_ss[valid] + orientation_ss[valid]) /
        total_ss[valid]
    )
  )
}

original_profile <- decompose_profile(scores)

print(original_profile)

# ============================================================
# 5. Weight sensitivity analysis
# ============================================================

# Generate positive weights that sum to one.
# Larger concentration values produce more equal weights.

get_weights <- function(k, concentration) {
  
  w <- rgamma(k, shape = concentration)
  
  w / sum(w)
  
}

weight_conditions <- c(
  Moderate = 10,
  Substantial = 2
)

weight_results <- list()
weight_profile_results <- list()

for (condition in names(weight_conditions)) {
  
  concentration <- weight_conditions[[condition]]
  
  for (b in 1:B) {
    
    weighted_scores <- scores
    
    for (group in names(item_groups)) {
      
      items <- item_groups[[group]]
      
      w <- get_weights(
        length(items),
        concentration
      )
      
      # Weights sum to one; multiply by item count for a sum-score metric.
      weighted_score <- length(items) * as.vector(
        as.matrix(dat[, items, drop = FALSE]) %*% w
      )
      
      weighted_scores[[group]] <- weighted_score
      
      weight_results[[length(weight_results) + 1]] <-
        data.frame(
          Condition = condition,
          Replication = b,
          Subelement = group,
          Pearson = cor(
            scores[[group]],
            weighted_score
          ),
          Spearman = cor(
            scores[[group]],
            weighted_score,
            method = "spearman"
          ),
          Mean_absolute_difference = mean(
            abs(scores[[group]] - weighted_score)
          ),
          Max_weight = max(w)
        )
    }
    
    profile_result <- decompose_profile(
      weighted_scores
    )
    
    weight_profile_results[[
      length(weight_profile_results) + 1
    ]] <- data.frame(
      Condition = condition,
      Replication = b,
      as.list(profile_result)
    )
  }
}

weight_results <- bind_rows(weight_results)

weight_profile_results <- bind_rows(
  weight_profile_results
)

weight_summary <- weight_results |>
  group_by(Condition, Subelement) |>
  summarise(
    Median_Pearson = median(Pearson),
    Lower_Pearson = quantile(Pearson, 0.025),
    Median_Spearman = median(Spearman),
    Lower_Spearman = quantile(Spearman, 0.025),
    Mean_absolute_difference =
      mean(Mean_absolute_difference),
    Mean_max_weight = mean(Max_weight),
    .groups = "drop"
  )

weight_profile_summary <- weight_profile_results |>
  pivot_longer(
    cols = c(Domain, Orientation,
             Interaction, Combined),
    names_to = "Component",
    values_to = "Proportion"
  ) |>
  group_by(Condition, Component) |>
  summarise(
    Median = median(Proportion),
    Lower_2.5 = quantile(Proportion, 0.025),
    Upper_97.5 = quantile(Proportion, 0.975),
    .groups = "drop"
  )

print(weight_summary)
print(weight_profile_summary)

# ============================================================

write.csv(weight_summary,file.path(output_dir,"weight_summary.csv"),row.names=FALSE)
write.csv(weight_profile_summary,file.path(output_dir,"weight_profile_summary.csv"),row.names=FALSE)
saveRDS(list(weight_results=weight_results,weight_profile_results=weight_profile_results,
 original_profile=original_profile),file.path(output_dir,"weight_results.rds"))
writeLines("Random-weight quantiles are perturbation summaries, not sampling confidence intervals. The supplied algorithm is retained; the manuscript refers to supplementary weighting details not separately supplied.",file.path(output_dir,"NOTES.txt"))
}


# ==================== 03_orientation ====================
stages[["03_orientation"]] <- function(cfg) {

library(dplyr)
library(tidyr)
library(ggplot2)

dat <- readRDS(cfg$imputed_file)

output_dir <- file.path(cfg$output_dir, "Orientation_Results")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(output_dir, showWarnings = FALSE)

# 1. Calculate sub-element sum scores

item_groups <- list(
  Dependence      = paste0("b1", 1:10),
  Independence    = paste0("b2", 1:10),
  Constraints     = paste0("b3", 1:10),
  Freedom         = paste0("b4", 1:10),
  Lack_of_control = paste0("b5", 1:10),
  Control         = paste0("b6", 1:10)
)

scores <- as.data.frame(
  lapply(item_groups, function(items) {
    rowSums(dat[, items, drop = FALSE])
  })
)

# 2. Calculate love-element and orientation scores

analysis_data <- scores |>
  mutate(
    Intimacy = (Dependence + Independence) / 2,
    Commitment = (Constraints + Freedom) / 2,
    Passion = (Lack_of_control + Control) / 2,
    
    Giving = (
      Dependence + Constraints + Lack_of_control
    ) / 3,
    
    Receiving = (
      Independence + Freedom + Control
    ) / 3,
    
    Orientation = Giving - Receiving,
    
    Q276 = dat$Q276,
    Q277 = dat$Q277
  )

# 3. Compare the two regression models

outcomes <- c("Q276", "Q277")

results <- lapply(outcomes, function(outcome) {
  
  d <- analysis_data |>
    select(
      all_of(outcome),
      Intimacy,
      Commitment,
      Passion,
      Orientation
    ) |>
    drop_na()
  
  model1 <- lm(
    reformulate(
      c("Intimacy", "Commitment", "Passion"),
      response = outcome
    ),
    data = d
  )
  
  model2 <- lm(
    reformulate(
      c(
        "Intimacy",
        "Commitment",
        "Passion",
        "Orientation"
      ),
      response = outcome
    ),
    data = d
  )
  
  test <- anova(model1, model2)
  
  r2_m1 <- summary(model1)$r.squared
  r2_m2 <- summary(model2)$r.squared
  
  b <- coef(model2)["Orientation"]
  
  ci <- confint(model2)["Orientation", ]
  
  data.frame(
    Outcome = outcome,
    N = nobs(model2),
    
    R2_Model1 = r2_m1,
    R2_Model2 = r2_m2,
    Delta_R2 = r2_m2 - r2_m1,
    
    Partial_R2 = (
      r2_m2 - r2_m1
    ) / (1 - r2_m1),
    
    F = test$F[2],
    df1 = test$Df[2],
    df2 = df.residual(model2),
    p_value = test$`Pr(>F)`[2],
    
    B = unname(b),
    
    Standardized_beta = unname(
      b * sd(d$Orientation) / sd(d[[outcome]])
    ),
    
    Lower_CI = ci[1],
    Upper_CI = ci[2],
    
    BIC_Model1 = BIC(model1),
    BIC_Model2 = BIC(model2)
  )
})

results <- bind_rows(results) |>
  mutate(
    p_Holm = p.adjust(p_value, method = "holm")
  )

print(results, digits = 4)

write.csv(
  results,
  file.path(output_dir, "orientation_results.csv"),
  row.names = FALSE
)

# 4. Plot explained variance

plot_data <- results |>
  select(Outcome, R2_Model1, R2_Model2) |>
  pivot_longer(
    cols = starts_with("R2_"),
    names_to = "Model",
    values_to = "R2"
  ) |>
  mutate(
    Model = factor(
      Model,
      levels = c("R2_Model1", "R2_Model2"),
      labels = c(
        "Love elements",
        "Love elements + Orientation"
      )
    )
  )

p <- ggplot(
  plot_data,
  aes(x = Outcome, y = R2, fill = Model)
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.65,
    color = "black"
  ) +
  geom_text(
    aes(label = sprintf("%.1f%%", R2 * 100)),
    position = position_dodge(width = 0.75),
    vjust = -0.5,
    size = 4
  ) +
  scale_fill_manual(
    values = c("grey80", "grey40")
  ) +
  scale_x_discrete(
    limits = c("Q276", "Q277"),
    labels = c(
      "Q276" = "Relationship happiness (Q276)",
      "Q277" = "Relationship satisfaction (Q277)"
    )
  ) +
  scale_y_continuous(
    labels = scales::label_percent(),
    limits = c(0, 1)
  ) +
  labs(
    x = NULL,
    y = "Proportion of explained variance",
    fill = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    legend.position = "bottom"
  )

print(p)

ggsave(
  file.path(output_dir, "orientation_explanatory_value.pdf"),
  p,
  width = 7,
  height = 4.5
)
}
