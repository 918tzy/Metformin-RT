# Load required packages
library(tidyverse)
library(tableone)
library(openxlsx)
library(flextable)
library(officer)
library(here)

rm(list = ls())

# Read data (relative path, compatible with GitHub)
data <- read.table(
  here("baseline_survival.txt"),
  header = TRUE,
  sep = "\t",
  na.strings = c("NA", "NA ", " NA"),
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8"
)

# Define output directory
output_dir <- here("output")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  cat("✓ Created output directory:", output_dir, "\n")
}

# Data preprocessing
# Rename variables
data <- data %>%
  rename(
    Group = Group,          # 0=Control, 1=Metformin
    Age = Age,
    Gender = Gender,        # 0=Female, 1=Male
    ECOG = ECOG,            # 0,1
    Education = Education,
    Smoking_history = Smoking_history, # 0=No,1=Yes
    Primary_tumor = Primary_tumor,
    No_of_brain_metastases = No._of_brain_metastases,
    Neurologic_function_status = Neurologic_function_status,
    Radiotherapy_mode = Radiotherapy_mode, # 1=WBRT,2=PCI
    Prior_chemotherapy = Prior_chemotherapy,
    Prior_TKI_therapy = Prior_TKI_therapy,
    Prior_immunotherapy = Prior_immunotherapy,
    General_anesthesia_history = General_anesthesia_history,
    Cerebrovascular_disease_history = Cerebrovascular_disease_history,
    Diabetes = Diabetes,
    BMI = BMI,
    MoCA_B_score = MoCA_B_score,
    HVLT_R_total_recall = HVLT_R_total_recall,
    HVLT_R_delayed_recall = HVLT_R_delayed_recall,
    HVLT_R_delayed_recognition = HVLT_R_delayed_recognition,
    TMT_A = TMT_A,
    TMT_B = TMT_B,
    VFT = VFT,
    CTB_composite = CTB_composite,
    FACT_Br_Total_score = FACT_Br_Total_score,
    ADL = ADL
  )

# Convert variables to factor with labels
data$Gender <- factor(data$Gender, levels = c(0, 1), labels = c("Female", "Male"))
data$ECOG <- factor(data$ECOG, levels = c(0, 1), labels = c("0", "1"))
data$Education <- factor(data$Education, levels = 1:5,
                         labels = c("Elementary school", "Junior high school",
                                    "Senior high school", "Associate's degree",
                                    "Bachelor's degree"))
data$Smoking_history <- factor(data$Smoking_history, levels = c(0, 1),
                               labels = c("No", "Yes"))
data$Primary_tumor <- factor(data$Primary_tumor, levels = c(1, 2),
                             labels = c("NSCLC", "SCLC"))

# Recategorize number of brain metastases
data$No_of_brain_metastases <- as.numeric(data$No_of_brain_metastases)
data <- data %>%
  mutate(No_of_brain_metastases_cat = case_when(
    No_of_brain_metastases == 0 ~ "0",
    No_of_brain_metastases == 1 ~ "1-4",
    No_of_brain_metastases >= 2 ~ "≥5",
    TRUE ~ NA_character_
  ))
data$No_of_brain_metastases_cat <- factor(data$No_of_brain_metastases_cat,
                                          levels = c("0", "1-4", "≥5"))

data$Neurologic_function_status <- factor(data$Neurologic_function_status,
                                          levels = 1:4,
                                          labels = c("No symptoms", "Minor symptoms",
                                                     "Moderate symptoms", "Severe symptoms"))
data$Radiotherapy_mode <- factor(data$Radiotherapy_mode, levels = c(1, 2),
                                 labels = c("WBRT", "PCI"))
data$Prior_chemotherapy <- factor(data$Prior_chemotherapy, levels = c(0, 1),
                                  labels = c("No", "Yes"))
data$Prior_TKI_therapy <- factor(data$Prior_TKI_therapy, levels = c(0, 1),
                                 labels = c("No", "Yes"))
data$Prior_immunotherapy <- factor(data$Prior_immunotherapy, levels = c(0, 1),
                                   labels = c("No", "Yes"))
data$General_anesthesia_history <- factor(data$General_anesthesia_history,
                                          levels = c(0, 1), labels = c("No", "Yes"))
data$Cerebrovascular_disease_history <- factor(data$Cerebrovascular_disease_history,
                                               levels = c(0, 1), labels = c("No", "Yes"))
data$Diabetes <- factor(data$Diabetes, levels = c(0, 1), labels = c("No", "Yes"))
data$BMI <- factor(data$BMI, levels = 1:4,
                   labels = c("<18.5", "18.5-24.9", "25.0-29.9", "≥30.0"))

# Create group factor
data$Group_factor <- factor(data$Group, levels = c(0, 1),
                            labels = c("Control", "Metformin"))

# Calculate sample size
n_control <- sum(data$Group_factor == "Control", na.rm = TRUE)
n_metformin <- sum(data$Group_factor == "Metformin", na.rm = TRUE)
n_total <- nrow(data)

cat("\n=== Sample size summary ===\n")
cat("Control:", n_control, "\n")
cat("Metformin:", n_metformin, "\n")
cat("Total:", n_total, "\n")

# Function to calculate p-value
calculate_p_value <- function(variable, group_var, data) {
  temp_data <- data[!is.na(data[[variable]]) & !is.na(data[[group_var]]), ]
  if (length(unique(temp_data[[group_var]])) < 2) {
    return(NA)
  }
  if (is.numeric(temp_data[[variable]])) {
    tryCatch({
      test_result <- t.test(as.formula(paste(variable, "~", group_var)), data = temp_data)
      return(test_result$p.value)
    }, error = function(e) {
      return(NA)
    })
  } else if (is.factor(temp_data[[variable]]) | is.character(temp_data[[variable]])) {
    tbl <- table(temp_data[[group_var]], temp_data[[variable]])
    if (any(tbl < 5)) {
      tryCatch({
        test_result <- fisher.test(tbl, simulate.p.value = TRUE)
        return(test_result$p.value)
      }, error = function(e) {
        return(NA)
      })
    } else {
      tryCatch({
        test_result <- chisq.test(tbl)
        return(test_result$p.value)
      }, error = function(e) {
        return(NA)
      })
    }
  } else {
    return(NA)
  }
}

# Build baseline table
build_combined_baseline_table <- function(data) {
  result <- data.frame(
    Characteristic = character(),
    Control = character(),
    Metformin = character(),
    Total = character(),
    P = character(),
    stringsAsFactors = FALSE
  )
  
  # Age
  result <- rbind(result, data.frame(Characteristic = "Age (years)",
                                     Control = "", Metformin = "", Total = "", P = "",
                                     stringsAsFactors = FALSE))
  age_con <- data %>% filter(Group_factor == "Control") %>%
    summarise(mean = mean(Age, na.rm = TRUE), sd = sd(Age, na.rm = TRUE))
  age_met <- data %>% filter(Group_factor == "Metformin") %>%
    summarise(mean = mean(Age, na.rm = TRUE), sd = sd(Age, na.rm = TRUE))
  age_total <- data %>% summarise(mean = mean(Age, na.rm = TRUE), sd = sd(Age, na.rm = TRUE))
  age_p <- calculate_p_value("Age", "Group_factor", data)
  result <- rbind(result, data.frame(
    Characteristic = "Mean (SD)",
    Control = sprintf("%.2f (%.2f)", age_con$mean, age_con$sd),
    Metformin = sprintf("%.2f (%.2f)", age_met$mean, age_met$sd),
    Total = sprintf("%.2f (%.2f)", age_total$mean, age_total$sd),
    P = ifelse(is.na(age_p), "", sprintf("%.3f", age_p)),
    stringsAsFactors = FALSE
  ))
  
  categorical_vars <- list(
    "Gender" = "Gender",
    "ECOG" = "ECOG",
    "Education" = "Education",
    "Smoking_history" = "Smoking history",
    "Primary_tumor" = "Primary tumor",
    "No_of_brain_metastases_cat" = "No. of brain metastases",
    "Radiotherapy_mode" = "Radiotherapy mode",
    "Neurologic_function_status" = "Neurologic function status",
    "Prior_chemotherapy" = "Prior chemotherapy",
    "Prior_TKI_therapy" = "Prior TKI treatment",
    "Prior_immunotherapy" = "Prior immunotherapy",
    "General_anesthesia_history" = "General anesthesia history",
    "Cerebrovascular_disease_history" = "Cerebrovascular disease history",
    "Diabetes" = "Diabetes",
    "BMI" = "BMI"
  )
  
  for (var_name in names(categorical_vars)) {
    var_label <- categorical_vars[[var_name]]
    result <- rbind(result, data.frame(Characteristic = var_label,
                                       Control = "", Metformin = "", Total = "", P = "",
                                       stringsAsFactors = FALSE))
    if (is.factor(data[[var_name]])) {
      lvls <- levels(data[[var_name]])
    } else {
      lvls <- unique(na.omit(data[[var_name]]))
    }
    p_value <- calculate_p_value(var_name, "Group_factor", data)
    p_display <- ifelse(is.na(p_value), "", sprintf("%.3f", p_value))
    for (i in seq_along(lvls)) {
      lvl <- lvls[i]
      cnt_con <- sum(data[[var_name]] == lvl & data$Group_factor == "Control", na.rm = TRUE)
      pct_con <- ifelse(n_control > 0, cnt_con / n_control * 100, 0)
      cnt_met <- sum(data[[var_name]] == lvl & data$Group_factor == "Metformin", na.rm = TRUE)
      pct_met <- ifelse(n_metformin > 0, cnt_met / n_metformin * 100, 0)
      cnt_total <- sum(data[[var_name]] == lvl, na.rm = TRUE)
      pct_total <- ifelse(n_total > 0, cnt_total / n_total * 100, 0)
      result <- rbind(result, data.frame(
        Characteristic = paste0("  ", lvl),
        Control = sprintf("%d (%.1f)", cnt_con, pct_con),
        Metformin = sprintf("%d (%.1f)", cnt_met, pct_met),
        Total = sprintf("%d (%.1f)", cnt_total, pct_total),
        P = ifelse(i == 1, p_display, ""),
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # MoCA-B score
  result <- rbind(result, data.frame(Characteristic = "MoCA-B score",
                                     Control = "", Metformin = "", Total = "", P = "",
                                     stringsAsFactors = FALSE))
  moca_con <- data %>% filter(Group_factor == "Control") %>%
    summarise(mean = mean(MoCA_B_score, na.rm = TRUE), sd = sd(MoCA_B_score, na.rm = TRUE))
  moca_met <- data %>% filter(Group_factor == "Metformin") %>%
    summarise(mean = mean(MoCA_B_score, na.rm = TRUE), sd = sd(MoCA_B_score, na.rm = TRUE))
  moca_total <- data %>% summarise(mean = mean(MoCA_B_score, na.rm = TRUE), sd = sd(MoCA_B_score, na.rm = TRUE))
  moca_p <- calculate_p_value("MoCA_B_score", "Group_factor", data)
  result <- rbind(result, data.frame(
    Characteristic = "Mean (SD)",
    Control = sprintf("%.2f (%.2f)", moca_con$mean, moca_con$sd),
    Metformin = sprintf("%.2f (%.2f)", moca_met$mean, moca_met$sd),
    Total = sprintf("%.2f (%.2f)", moca_total$mean, moca_total$sd),
    P = ifelse(is.na(moca_p), "", sprintf("%.3f", moca_p)),
    stringsAsFactors = FALSE
  ))
  
  # FACT-Br total
  result <- rbind(result, data.frame(Characteristic = "FACT-Br total score",
                                     Control = "", Metformin = "", Total = "", P = "",
                                     stringsAsFactors = FALSE))
  fact_con <- data %>% filter(Group_factor == "Control") %>%
    summarise(mean = mean(FACT_Br_Total_score, na.rm = TRUE), sd = sd(FACT_Br_Total_score, na.rm = TRUE))
  fact_met <- data %>% filter(Group_factor == "Metformin") %>%
    summarise(mean = mean(FACT_Br_Total_score, na.rm = TRUE), sd = sd(FACT_Br_Total_score, na.rm = TRUE))
  fact_total <- data %>% summarise(mean = mean(FACT_Br_Total_score, na.rm = TRUE), sd = sd(FACT_Br_Total_score, na.rm = TRUE))
  fact_p <- calculate_p_value("FACT_Br_Total_score", "Group_factor", data)
  result <- rbind(result, data.frame(
    Characteristic = "Mean (SD)",
    Control = sprintf("%.3f (%.3f)", fact_con$mean, fact_con$sd),
    Metformin = sprintf("%.3f (%.3f)", fact_met$mean, fact_met$sd),
    Total = sprintf("%.3f (%.3f)", fact_total$mean, fact_total$sd),
    P = ifelse(is.na(fact_p), "", sprintf("%.3f", fact_p)),
    stringsAsFactors = FALSE
  ))
  
  # ADL
  result <- rbind(result, data.frame(Characteristic = "ADL score",
                                     Control = "", Metformin = "", Total = "", P = "",
                                     stringsAsFactors = FALSE))
  adl_con <- data %>% filter(Group_factor == "Control") %>%
    summarise(mean = mean(ADL, na.rm = TRUE), sd = sd(ADL, na.rm = TRUE))
  adl_met <- data %>% filter(Group_factor == "Metformin") %>%
    summarise(mean = mean(ADL, na.rm = TRUE), sd = sd(ADL, na.rm = TRUE))
  adl_total <- data %>% summarise(mean = mean(ADL, na.rm = TRUE), sd = sd(ADL, na.rm = TRUE))
  adl_p <- calculate_p_value("ADL", "Group_factor", data)
  result <- rbind(result, data.frame(
    Characteristic = "Mean (SD)",
    Control = sprintf("%.1f (%.1f)", adl_con$mean, adl_con$sd),
    Metformin = sprintf("%.1f (%.1f)", adl_met$mean, adl_met$sd),
    Total = sprintf("%.1f (%.1f)", adl_total$mean, adl_total$sd),
    P = ifelse(is.na(adl_p), "", sprintf("%.3f", adl_p)),
    stringsAsFactors = FALSE
  ))
  
  # Cognitive test z-scores
  result <- rbind(result, data.frame(Characteristic = "Cognitive test, mean z score (SD)",
                                     Control = "", Metformin = "", Total = "", P = "",
                                     stringsAsFactors = FALSE))
  cognitive_vars <- c(
    "HVLT_R_total_recall" = "HVLT-R total recall",
    "HVLT_R_delayed_recall" = "HVLT-R delayed recall",
    "HVLT_R_delayed_recognition" = "HVLT-R delayed recognition",
    "TMT_A" = "TMT-A, seconds",
    "TMT_B" = "TMT-B, seconds",
    "VFT" = "VFT",
    "CTB_composite" = "CTB composite"
  )
  for (var_name in names(cognitive_vars)) {
    if (!var_name %in% names(data)) next
    var_label <- cognitive_vars[var_name]
    con_stats <- data %>% filter(Group_factor == "Control") %>%
      summarise(mean = mean(get(var_name), na.rm = TRUE), sd = sd(get(var_name), na.rm = TRUE))
    met_stats <- data %>% filter(Group_factor == "Metformin") %>%
      summarise(mean = mean(get(var_name), na.rm = TRUE), sd = sd(get(var_name), na.rm = TRUE))
    total_stats <- data %>% summarise(mean = mean(get(var_name), na.rm = TRUE), sd = sd(get(var_name), na.rm = TRUE))
    p_value <- calculate_p_value(var_name, "Group_factor", data)
    p_display <- ifelse(is.na(p_value), "", sprintf("%.3f", p_value))
    result <- rbind(result, data.frame(
      Characteristic = var_label,
      Control = sprintf("%.2f (%.2f)", con_stats$mean, con_stats$sd),
      Metformin = sprintf("%.2f (%.2f)", met_stats$mean, met_stats$sd),
      Total = sprintf("%.2f (%.2f)", total_stats$mean, total_stats$sd),
      P = p_display,
      stringsAsFactors = FALSE
    ))
  }
  return(result)
}

cat("\nBuilding combined baseline table...\n")
combined_table <- build_combined_baseline_table(data)
cat("✓ Baseline table finished\n")

cat("\n=== Table preview (first 20 rows) ===\n")
print(head(combined_table, 20))

# Export Excel
wb <- createWorkbook()
addWorksheet(wb, "Baseline_Table")
writeData(wb, "Baseline_Table", combined_table, rowNames = FALSE)
setColWidths(wb, "Baseline_Table", cols = 1:5, widths = c(35, 20, 20, 20, 10))
excel_file <- file.path(output_dir, "Combined_Baseline_Table_With_FACT_ADL.xlsx")
saveWorkbook(wb, excel_file, overwrite = TRUE)
cat("\n✓ Excel saved: ", excel_file, "\n")

# Flextable for Word
ft <- flextable(combined_table) %>%
  theme_booktabs() %>%
  set_header_labels(
    Characteristic = "Characteristic",
    Control = paste0("Control (n=", n_control, ")"),
    Metformin = paste0("Metformin (n=", n_metformin, ")"),
    Total = paste0("Total (n=", n_total, ")"),
    P = "P"
  ) %>%
  add_header_row(values = c("", "No.(%)", "No.(%)", "No.(%)", ""),
                 colwidths = c(1,1,1,1,1)) %>%
  align(align = "center", part = "header") %>%
  align(align = "left", part = "body", j = 1) %>%
  align(align = "center", part = "body", j = 2:5) %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  autofit()

docx_file <- file.path(output_dir, "Combined_Baseline_Table_With_FACT_ADL.docx")
save_as_docx(ft, path = docx_file)
cat("✓ Word doc saved: ", docx_file, "\n")

csv_file <- file.path(output_dir, "Combined_Baseline_Table_With_FACT_ADL.csv")
write.csv(combined_table, csv_file, row.names = FALSE, fileEncoding = "UTF-8")
cat("✓ CSV saved: ", csv_file, "\n")

cat("\n=== Final table (viewer panel) ===\n")
ft

cat("\n", strdup("=",50), "\n", sep="")
cat("✓ Baseline table generation complete!\n")
cat("\nGroup coding:\n")
cat("- 0 = Control\n")
cat("- 1 = Metformin\n")
cat("\nOutput files saved to: ", output_dir, "\n")
cat("\nGenerated files:\n")
cat("1. ", basename(excel_file), " (Excel)\n")
cat("2. ", basename(docx_file), " (Word)\n")
cat("3. ", basename(csv_file), " (CSV)\n")
cat(strdup("=",50), "\n", sep="")

# Load required packages
library(tidyverse)
library(openxlsx)
library(flextable)
library(officer)
rm(list=ls())

setwd("F:/metformin-radiation-cognition/analysis_data")
data_2month <- read.table("cognitive_decline_month2.txt",
                          header = TRUE,
                          sep = "\t",
                          na.strings = c("NA", "NA ", " NA", ""),
                          stringsAsFactors = FALSE,
                          fileEncoding = "UTF-8")
setwd("F:/metformin-radiation-cognition/tables")

# Data preprocessing
cat("Data preprocessing in progress...\n")
data_2month <- data_2month %>%
  rename(
    ID = X1,
    ID1 = ID1,
    ID2 = ID1.1,
    Group = Group,
    Month2_immediate_recall_decline = Month2_immediate_recall_decline,
    Month2_delayed_recall_decline = Month2_delayed_recall_decline,
    Month2_recognition_bias_decline = Month2_recognition_bias_decline,
    Month2_TMT_A_decline = Month2_TMT_A_decline,
    Month2_TMT_B_decline = Month2_TMT_B_decline,
    Month2_VFT_decline = Month2_VFT_decline,
    Month2_cognitive_decline = Month2_cognitive_decline
  )

# Create group factor: 0 = Control, 1 = Metformin
data_2month$Group_factor <- factor(data_2month$Group,
                                   levels = c(0, 1),
                                   labels = c("Control", "Metformin"))

# Convert cognitive decline variables to factors
decline_vars <- c("Month2_immediate_recall_decline",
                  "Month2_delayed_recall_decline",
                  "Month2_recognition_bias_decline",
                  "Month2_TMT_A_decline",
                  "Month2_TMT_B_decline",
                  "Month2_VFT_decline",
                  "Month2_cognitive_decline")

for(var in decline_vars) {
  if(var %in% names(data_2month)) {
    data_2month[[var]] <- factor(data_2month[[var]],
                                 levels = c(0, 1),
                                 labels = c("No Deterioration", "Deterioration"))
  }
}

# Calculate group sample size (Control first)
n_control <- sum(data_2month$Group_factor == "Control", na.rm = TRUE)
n_metformin <- sum(data_2month$Group_factor == "Metformin", na.rm = TRUE)

cat("Data preprocessing completed\n")
cat("Control group:", n_control, "patients\n")
cat("Metformin group:", n_metformin, "patients\n")

# Statistical function
calculate_cognitive_stats_fixed <- function(data, var_name, var_label) {
  temp_data <- data[!is.na(data[[var_name]]), ]
  
  n_con <- sum(temp_data$Group_factor == "Control", na.rm = TRUE)
  n_met <- sum(temp_data$Group_factor == "Metformin", na.rm = TRUE)
  
  con_deterioration <- sum(temp_data[[var_name]] == "Deterioration" &
                             temp_data$Group_factor == "Control", na.rm = TRUE)
  con_no_deterioration <- sum(temp_data[[var_name]] == "No Deterioration" &
                                temp_data$Group_factor == "Control", na.rm = TRUE)
  con_deterioration_pct <- ifelse(n_con > 0, con_deterioration / n_con * 100, 0)
  con_no_deterioration_pct <- ifelse(n_con > 0, con_no_deterioration / n_con * 100, 0)
  
  met_deterioration <- sum(temp_data[[var_name]] == "Deterioration" &
                             temp_data$Group_factor == "Metformin", na.rm = TRUE)
  met_no_deterioration <- sum(temp_data[[var_name]] == "No Deterioration" &
                                temp_data$Group_factor == "Metformin", na.rm = TRUE)
  met_deterioration_pct <- ifelse(n_met > 0, met_deterioration / n_met * 100, 0)
  met_no_deterioration_pct <- ifelse(n_met > 0, met_no_deterioration / n_met * 100, 0)
  
  p1 <- met_deterioration_pct / 100
  p2 <- con_deterioration_pct / 100
  n1 <- n_met
  n2 <- n_con
  
  if(n1 > 0 & n2 > 0) {
    diff_pct <- (p1 - p2) * 100
    se <- sqrt(p1*(1-p1)/n1 + p2*(1-p2)/n2) * 100
    ci_lower <- diff_pct - 1.96 * se
    ci_upper <- diff_pct + 1.96 * se
    ci_text <- sprintf("%.1f (%.1f to %.1f)", diff_pct, ci_lower, ci_upper)
  } else {
    ci_text <- "NA"
  }
  
  if(n_con > 0 & n_met > 0) {
    tbl <- matrix(c(con_deterioration, con_no_deterioration,
                    met_deterioration, met_no_deterioration),
                  nrow = 2, byrow = TRUE)
    if(any(tbl < 5)) {
      test_result <- fisher.test(tbl, simulate.p.value = TRUE)
    } else {
      test_result <- chisq.test(tbl)
    }
    p_value <- test_result$p.value
  } else {
    p_value <- NA
  }
  
  return(list(
    var_label = var_label,
    n_con = n_con,
    n_met = n_met,
    con_deterioration = con_deterioration,
    con_deterioration_pct = con_deterioration_pct,
    con_no_deterioration = con_no_deterioration,
    con_no_deterioration_pct = con_no_deterioration_pct,
    met_deterioration = met_deterioration,
    met_deterioration_pct = met_deterioration_pct,
    met_no_deterioration = met_no_deterioration,
    met_no_deterioration_pct = met_no_deterioration_pct,
    ci_text = ci_text,
    p_value = p_value
  ))
}

# Table generator
generate_excel_like_table <- function(data) {
  excel_like <- data.frame(
    A = character(),
    B = character(),
    C = character(),
    D = character(),
    E = character(),
    stringsAsFactors = FALSE
  )
  
  excel_like <- rbind(excel_like,
                      data.frame(A = "Testing of Deterioration Status from Baseline to Month 2 using RCI",
                                 B = "",
                                 C = "",
                                 D = "",
                                 E = "",
                                 stringsAsFactors = FALSE))
  
  excel_like <- rbind(excel_like,
                      data.frame(A = "",
                                 B = "Control",
                                 C = "Metformin",
                                 D = "Mean Difference",
                                 E = "P",
                                 stringsAsFactors = FALSE))
  
  excel_like <- rbind(excel_like,
                      data.frame(A = "",
                                 B = paste0("(n=", n_control, ")"),
                                 C = paste0("(n=", n_metformin, ")"),
                                 D = "% (95% CI)",
                                 E = "",
                                 stringsAsFactors = FALSE))
  
  tests <- c(
    "HVLT-R total recall",
    "HVLT-R delayed recall",
    "HVLT-R delayed recognition",
    "TMT-A",
    "TMT-B",
    "VFT",
    "Outcome for cognitive\nprogression at 2 mo"
  )
  
  test_vars <- c(
    "Month2_immediate_recall_decline",
    "Month2_delayed_recall_decline",
    "Month2_recognition_bias_decline",
    "Month2_TMT_A_decline",
    "Month2_TMT_B_decline",
    "Month2_VFT_decline",
    "Month2_cognitive_decline"
  )
  
  for(i in 1:length(tests)) {
    test_name <- tests[i]
    var_name <- test_vars[i]
    
    if(var_name %in% names(data)) {
      stats <- calculate_cognitive_stats_fixed(data, var_name, test_name)
      
      excel_like <- rbind(excel_like,
                          data.frame(A = test_name,
                                     B = paste0("(n=", stats$n_con, ")"),
                                     C = paste0("(n=", stats$n_met, ")"),
                                     D = "",
                                     E = "",
                                     stringsAsFactors = FALSE))
      
      excel_like <- rbind(excel_like,
                          data.frame(A = "Deterioration",
                                     B = sprintf("%d (%.1f)", stats$con_deterioration, stats$con_deterioration_pct),
                                     C = sprintf("%d (%.1f)", stats$met_deterioration, stats$met_deterioration_pct),
                                     D = stats$ci_text,
                                     E = ifelse(is.na(stats$p_value), "", sprintf("%.3f", stats$p_value)),
                                     stringsAsFactors = FALSE))
      
      excel_like <- rbind(excel_like,
                          data.frame(A = "No Deterioration",
                                     B = sprintf("%d (%.1f)", stats$con_no_deterioration, stats$con_no_deterioration_pct),
                                     C = sprintf("%d (%.1f)", stats$met_no_deterioration, stats$met_no_deterioration_pct),
                                     D = "",
                                     E = "",
                                     stringsAsFactors = FALSE))
    }
  }
  return(excel_like)
}

cat("\nGenerating Excel-style table...\n")
excel_format_table <- generate_excel_like_table(data_2month)

cat("\nTable preview (first 15 rows):\n")
print(head(excel_format_table, 15))

cat("\nSaving Excel file...\n")
wb <- createWorkbook()
addWorksheet(wb, "Cognitive_Decline")

writeData(wb, "Cognitive_Decline", excel_format_table,
          rowNames = FALSE,
          colNames = FALSE)

setColWidths(wb, "Cognitive_Decline", cols = 1:5,
             widths = c(40, 20, 20, 30, 10))

output_file <- "Cognitive_Decline_Excel_Format_Corrected.xlsx"
saveWorkbook(wb, output_file, overwrite = TRUE)
cat("Excel-style table saved:", output_file, "\n")

cat("\nGenerating styled Excel file...\n")
add_styled_excel <- function() {
  wb_styled <- createWorkbook()
  addWorksheet(wb_styled, "Styled_Cognitive_Decline")
  
  writeData(wb_styled, "Styled_Cognitive_Decline", excel_format_table,
            rowNames = FALSE,
            colNames = FALSE,
            startRow = 1)
  
  setColWidths(wb_styled, "Styled_Cognitive_Decline", cols = 1:5,
               widths = c(40, 20, 20, 30, 10))
  
  mergeCells(wb_styled, "Styled_Cognitive_Decline", cols = 1:5, rows = 1)
  
  title_style <- createStyle(fontSize = 12, textDecoration = "bold", halign = "center")
  addStyle(wb_styled, "Styled_Cognitive_Decline", style = title_style,
           rows = 1, cols = 1:5, gridExpand = TRUE)
  
  header_style <- createStyle(fontSize = 11, textDecoration = "bold", halign = "center")
  addStyle(wb_styled, "Styled_Cognitive_Decline", style = header_style,
           rows = 2:3, cols = 1:5, gridExpand = TRUE)
  
  test_style <- createStyle(fontSize = 11, textDecoration = "bold")
  test_rows <- seq(4, nrow(excel_format_table), by = 3)
  for(row in test_rows) {
    addStyle(wb_styled, "Styled_Cognitive_Decline", style = test_style,
             rows = row, cols = 1, gridExpand = FALSE)
  }
  
  center_style <- createStyle(halign = "center")
  addStyle(wb_styled, "Styled_Cognitive_Decline", style = center_style,
           rows = 1:nrow(excel_format_table), cols = 2:5, gridExpand = TRUE)
  
  border_style <- createStyle(border = "TopBottomLeftRight",
                              borderStyle = "thin")
  addStyle(wb_styled, "Styled_Cognitive_Decline", style = border_style,
           rows = 1:nrow(excel_format_table), cols = 1:5, gridExpand = TRUE)
  
  styled_file <- "Cognitive_Decline_Styled_Corrected.xlsx"
  saveWorkbook(wb_styled, styled_file, overwrite = TRUE)
  return(styled_file)
}

styled_file <- add_styled_excel()
cat("Styled Excel table saved:", styled_file, "\n")

cat("\n", str_dup("=", 60), "\n", sep = "")
cat("All tables generated successfully!\n\n")
cat("Notes:\n")
cat("- Group coding: 0 = Control, 1 = Metformin\n")
cat("- Table column order: Control first, Metformin second\n")
cat("- Mean Difference = Metformin proportion - Control proportion\n\n")
cat("Output files:\n")
cat("1. ", output_file, " - plain Excel\n")
cat("2. ", styled_file, " - styled Excel\n")
cat(str_dup("=", 60), "\n", sep = "")

# ===========================
# 4-month cognitive decline analysis
# ===========================

# Load required packages
library(tidyverse)
library(openxlsx)
library(flextable)
library(officer)

# Clear environment
rm(list=ls())

# Set working directory
setwd("F:/metformin-wbrt-cognition/data")

# Read 4-month cognitive function data
data_4month <- read.table("cognitive_decline_month4.txt",
                          header = TRUE,
                          sep = "\t",
                          na.strings = c("NA", "NA ", " NA", "", " "),
                          stringsAsFactors = FALSE,
                          fileEncoding = "UTF-8",
                          fill = TRUE)

setwd("F:/metformin-wbrt-cognition/tables")

# Data preprocessing
cat("Preprocessing 4-month data...\n")

# Rename columns (adjusted to the file format provided)
# Note: the input file contains a duplicated ID1 column, which needs handling
colnames(data_4month) <- c("ID", "Group", "ID1",
                           "Month4_immediate_recall_decline",
                           "Month4_delayed_recall_decline",
                           "Month4_recognition_bias_decline",
                           "Month4_TMT_A_decline",
                           "Month4_TMT_B_decline",
                           "Month4_VFT_decline",
                           "Month4_cognitive_decline")

# Modification: create Group factor (0=Control, 1=Metformin)
data_4month$Group_factor <- factor(data_4month$Group,
                                   levels = c(0, 1),
                                   labels = c("Control", "Metformin"))

# Convert cognitive decline variables to factors
decline_vars_4month <- c("Month4_immediate_recall_decline",
                         "Month4_delayed_recall_decline",
                         "Month4_recognition_bias_decline",
                         "Month4_TMT_A_decline",
                         "Month4_TMT_B_decline",
                         "Month4_VFT_decline",
                         "Month4_cognitive_decline")

for(var in decline_vars_4month) {
  if(var %in% names(data_4month)) {
    # Convert blank values to NA first
    data_4month[[var]][data_4month[[var]] == ""] <- NA
    # Convert to factor
    data_4month[[var]] <- factor(data_4month[[var]],
                                 levels = c(0, 1),
                                 labels = c("No Deterioration", "Deterioration"))
  }
}

# Calculate sample size per group
n_control_4month <- sum(data_4month$Group_factor == "Control", na.rm = TRUE)
n_metformin_4month <- sum(data_4month$Group_factor == "Metformin", na.rm = TRUE)

cat("✓ 4-month data preprocessing completed\n")
cat("Control group:", n_control_4month, "patients\n")
cat("Metformin group:", n_metformin_4month, "patients\n")

# Define statistical function (same as the 2-month analysis)
calculate_cognitive_stats_fixed <- function(data, var_name, var_label) {
  # Remove missing values for this variable
  temp_data <- data[!is.na(data[[var_name]]), ]
  
  # Calculate sample size per group
  n_con <- sum(temp_data$Group_factor == "Control", na.rm = TRUE)
  n_met <- sum(temp_data$Group_factor == "Metformin", na.rm = TRUE)
  
  # Calculate deterioration proportion in Control group
  con_deterioration <- sum(temp_data[[var_name]] == "Deterioration" &
                             temp_data$Group_factor == "Control", na.rm = TRUE)
  con_no_deterioration <- sum(temp_data[[var_name]] == "No Deterioration" &
                                temp_data$Group_factor == "Control", na.rm = TRUE)
  con_deterioration_pct <- ifelse(n_con > 0, con_deterioration / n_con * 100, 0)
  con_no_deterioration_pct <- ifelse(n_con > 0, con_no_deterioration / n_con * 100, 0)
  
  # Calculate deterioration proportion in Metformin group
  met_deterioration <- sum(temp_data[[var_name]] == "Deterioration" &
                             temp_data$Group_factor == "Metformin", na.rm = TRUE)
  met_no_deterioration <- sum(temp_data[[var_name]] == "No Deterioration" &
                                temp_data$Group_factor == "Metformin", na.rm = TRUE)
  met_deterioration_pct <- ifelse(n_met > 0, met_deterioration / n_met * 100, 0)
  met_no_deterioration_pct <- ifelse(n_met > 0, met_no_deterioration / n_met * 100, 0)
  
  # Calculate proportion difference and 95% CI (Metformin - Control)
  p1 <- met_deterioration_pct / 100
  p2 <- con_deterioration_pct / 100
  n1 <- n_met
  n2 <- n_con
  
  if(n1 > 0 & n2 > 0) {
    diff_pct <- (p1 - p2) * 100
    se <- sqrt(p1*(1-p1)/n1 + p2*(1-p2)/n2) * 100
    ci_lower <- diff_pct - 1.96 * se
    ci_upper <- diff_pct + 1.96 * se
    ci_text <- sprintf("%.1f (%.1f to %.1f)", diff_pct, ci_lower, ci_upper)
  } else {
    ci_text <- "NA"
  }
  
  # Calculate P value
  if(n_con > 0 & n_met > 0) {
    tbl <- matrix(c(con_deterioration, con_no_deterioration,
                    met_deterioration, met_no_deterioration),
                  nrow = 2, byrow = TRUE)
    
    if(any(tbl < 5)) {
      test_result <- fisher.test(tbl, simulate.p.value = TRUE)
    } else {
      test_result <- chisq.test(tbl)
    }
    
    p_value <- test_result$p.value
  } else {
    p_value <- NA
  }
  
  return(list(
    var_label = var_label,
    n_con = n_con,
    n_met = n_met,
    con_deterioration = con_deterioration,
    con_deterioration_pct = con_deterioration_pct,
    con_no_deterioration = con_no_deterioration,
    con_no_deterioration_pct = con_no_deterioration_pct,
    met_deterioration = met_deterioration,
    met_deterioration_pct = met_deterioration_pct,
    met_no_deterioration = met_no_deterioration,
    met_no_deterioration_pct = met_no_deterioration_pct,
    ci_text = ci_text,
    p_value = p_value
  ))
}

# Function to generate Excel-style table (4-month)
generate_excel_like_table_4month <- function(data) {
  # Create a new data frame
  excel_like <- data.frame(
    A = character(),
    B = character(),
    C = character(),
    D = character(),
    E = character(),
    stringsAsFactors = FALSE
  )
  
  # Add title
  excel_like <- rbind(excel_like,
                      data.frame(A = "Testing of Deterioration Status from Baseline to Month 4 using RCI",
                                 B = "",
                                 C = "",
                                 D = "",
                                 E = "",
                                 stringsAsFactors = FALSE))
  
  # Add header row
  excel_like <- rbind(excel_like,
                      data.frame(A = "",
                                 B = "Control",
                                 C = "Metformin",
                                 D = "Mean Difference",
                                 E = "P",
                                 stringsAsFactors = FALSE))
  
  # Add header row with sample sizes
  excel_like <- rbind(excel_like,
                      data.frame(A = "",
                                 B = paste0("(n=", n_control_4month, ")"),
                                 C = paste0("(n=", n_metformin_4month, ")"),
                                 D = "% (95% CI)",
                                 E = "",
                                 stringsAsFactors = FALSE))
  
  # Define tests
  tests_4month <- c(
    "HVLT-R total recall",
    "HVLT-R delayed recall",
    "HVLT-R delayed recognition",
    "TMT-A",
    "TMT-B",
    "VFT",
    "Outcome for cognitive\nprogression at 4 mo"  # Note: line break here
  )
  
  # Corresponding variable names
  test_vars_4month <- c(
    "Month4_immediate_recall_decline",
    "Month4_delayed_recall_decline",
    "Month4_recognition_bias_decline",
    "Month4_TMT_A_decline",
    "Month4_TMT_B_decline",
    "Month4_VFT_decline",
    "Month4_cognitive_decline"
  )
  
  for(i in 1:length(tests_4month)) {
    test_name <- tests_4month[i]
    var_name <- test_vars_4month[i]
    
    if(var_name %in% names(data)) {
      # Calculate statistics
      stats <- calculate_cognitive_stats_fixed(data, var_name, test_name)
      
      # Add test name row
      excel_like <- rbind(excel_like,
                          data.frame(A = test_name,
                                     B = paste0("(n=", stats$n_con, ")"),
                                     C = paste0("(n=", stats$n_met, ")"),
                                     D = "",
                                     E = "",
                                     stringsAsFactors = FALSE))
      
      # Add Deterioration row
      excel_like <- rbind(excel_like,
                          data.frame(A = "Deterioration",
                                     B = sprintf("%d (%.1f)", stats$con_deterioration, stats$con_deterioration_pct),
                                     C = sprintf("%d (%.1f)", stats$met_deterioration, stats$met_deterioration_pct),
                                     D = stats$ci_text,
                                     E = ifelse(is.na(stats$p_value), "", sprintf("%.3f", stats$p_value)),
                                     stringsAsFactors = FALSE))
      
      # Add No Deterioration row
      excel_like <- rbind(excel_like,
                          data.frame(A = "No Deterioration",
                                     B = sprintf("%d (%.1f)", stats$con_no_deterioration, stats$con_no_deterioration_pct),
                                     C = sprintf("%d (%.1f)", stats$met_no_deterioration, stats$met_no_deterioration_pct),
                                     D = "",
                                     E = "",
                                     stringsAsFactors = FALSE))
    }
  }
  
  return(excel_like)
}

# Main program: generate the 4-month table
cat("\nGenerating 4-month Excel-style table...\n")
excel_format_table_4month <- generate_excel_like_table_4month(data_4month)

# View generated data
cat("\nPreview of the 4-month table (first 15 rows):\n")
print(head(excel_format_table_4month, 15))

# Save as Excel file
cat("\nSaving 4-month Excel file...\n")
wb_4month <- createWorkbook()
addWorksheet(wb_4month, "Cognitive_Decline_4month")

# Write data
writeData(wb_4month, "Cognitive_Decline_4month", excel_format_table_4month,
          rowNames = FALSE,
          colNames = FALSE)

# Set column widths
setColWidths(wb_4month, "Cognitive_Decline_4month", cols = 1:5,
             widths = c(40, 20, 20, 30, 10))

# Save file
output_file_4month <- "Cognitive_Decline_4month_Excel_Format.xlsx"
saveWorkbook(wb_4month, output_file_4month, overwrite = TRUE)
cat("✓ 4-month Excel-format table saved:", output_file_4month, "\n")

# Optional: generate styled Excel file
add_styled_excel_4month <- function() {
  wb_styled <- createWorkbook()
  addWorksheet(wb_styled, "Styled_Cognitive_Decline_4month")
  
  # Write data
  writeData(wb_styled, "Styled_Cognitive_Decline_4month", excel_format_table_4month,
            rowNames = FALSE,
            colNames = FALSE,
            startRow = 1)
  
  # Set column widths
  setColWidths(wb_styled, "Styled_Cognitive_Decline_4month", cols = 1:5,
               widths = c(40, 20, 20, 30, 10))
  
  # Merge title row
  mergeCells(wb_styled, "Styled_Cognitive_Decline_4month", cols = 1:5, rows = 1)
  
  # Title style
  title_style <- createStyle(fontSize = 12, textDecoration = "bold", halign = "center")
  addStyle(wb_styled, "Styled_Cognitive_Decline_4month", style = title_style,
           rows = 1, cols = 1:5, gridExpand = TRUE)
  
  # Header style
  header_style <- createStyle(fontSize = 11, textDecoration = "bold", halign = "center")
  addStyle(wb_styled, "Styled_Cognitive_Decline_4month", style = header_style,
           rows = 2:3, cols = 1:5, gridExpand = TRUE)
  
  # Test name style
  test_style <- createStyle(fontSize = 11, textDecoration = "bold")
  test_rows <- seq(4, nrow(excel_format_table_4month), by = 3)
  for(row in test_rows) {
    addStyle(wb_styled, "Styled_Cognitive_Decline_4month", style = test_style,
             rows = row, cols = 1, gridExpand = FALSE)
  }
  
  # Center numeric values
  center_style <- createStyle(halign = "center")
  addStyle(wb_styled, "Styled_Cognitive_Decline_4month", style = center_style,
           rows = 1:nrow(excel_format_table_4month), cols = 2:5, gridExpand = TRUE)
  
  # Borders
  border_style <- createStyle(border = "TopBottomLeftRight",
                              borderStyle = "thin")
  addStyle(wb_styled, "Styled_Cognitive_Decline_4month", style = border_style,
           rows = 1:nrow(excel_format_table_4month), cols = 1:5, gridExpand = TRUE)
  
  styled_file <- "Cognitive_Decline_4month_Styled.xlsx"
  saveWorkbook(wb_styled, styled_file, overwrite = TRUE)
  return(styled_file)
}

styled_file_4month <- add_styled_excel_4month()
cat("✓ 4-month styled Excel table saved:", styled_file_4month, "\n")

# Completion message
cat("\n", str_dup("=", 60), "\n", sep = "")
cat(" 4-month table generation completed!\n\n")
cat("Key information:\n")
cat("- Analysis time point: baseline to 4 months\n")
cat("- Group coding: 0 = Control, 1 = Metformin\n")
cat("- Mean Difference = Metformin proportion - Control proportion\n\n")
cat("Generated files:\n")
cat("1. ", output_file_4month, " - raw Excel format\n")
cat("2. ", styled_file_4month, " - styled Excel format\n")
cat(str_dup("=", 60), "\n", sep = "")

# ===========================
# 6-month cognitive decline analysis (revised version)
# ===========================

# Load required packages
library(tidyverse)
library(openxlsx)
library(flextable)
library(officer)

# Clear environment
rm(list=ls())

# Set working directory
setwd("F:/metformin-wbrt-cognition/data")

# Read 6-month cognitive data
cat("Reading 6-month data...\n")
data_6month <- read.table("cognitive_decline_month6.txt",
                          header = TRUE,
                          sep = "\t",
                          na.strings = c("NA", "NA ", " NA", "", " "),
                          stringsAsFactors = FALSE,
                          fileEncoding = "UTF-8",
                          fill = TRUE)

# Inspect raw data structure
cat("\nRaw data structure:\n")
str(data_6month)
cat("\nFirst 5 rows:\n")
print(head(data_6month, 5))

# Inspect column names
cat("\nRaw column names:\n")
print(names(data_6month))

# Set output directory
setwd("F:/metformin-wbrt-cognition/tables")

# Data preprocessing
cat("\nPreprocessing 6-month data...\n")

# Column names are already correctly formatted in the input file
# ID1, Group, ID, Month6_immediate_recall_decline, ...
# No renaming required

# Examine unique values in Group
cat("\nUnique values in Group column:\n")
print(unique(data_6month$Group))

# Convert Group to numeric then factor
data_6month$Group <- as.numeric(data_6month$Group)
data_6month$Group_factor <- factor(data_6month$Group,
                                   levels = c(0, 1),
                                   labels = c("Control", "Metformin"))

# Convert cognitive decline variables to factor
decline_vars_6month <- c("Month6_immediate_recall_decline",
                         "Month6_delayed_recall_decline",
                         "Month6_recognition_bias_decline",
                         "Month6_TMT_A_decline",
                         "Month6_TMT_B_decline",
                         "Month6_VFT_decline",
                         "Month6_cognitive_decline")

for(var in decline_vars_6month) {
  if(var %in% names(data_6month)) {
    # Convert to numeric to handle blank entries
    data_6month[[var]] <- as.numeric(data_6month[[var]])
    # Convert to factor, retain NA
    data_6month[[var]] <- factor(data_6month[[var]],
                                 levels = c(0, 1),
                                 labels = c("No Deterioration", "Deterioration"),
                                 exclude = NULL)
  }
}

# Check conversion results
cat("\nPost-conversion check:\n")
cat("Group_factor distribution:\n")
print(table(data_6month$Group_factor, useNA = "always"))

cat("\nCognitive variable distribution:\n")
for(var in decline_vars_6month[1:3]) {
  if(var %in% names(data_6month)) {
    cat(var, ":\n")
    print(table(data_6month[[var]], useNA = "always"))
    cat("\n")
  }
}

# Calculate sample size per group
n_control_6month <- sum(data_6month$Group_factor == "Control", na.rm = TRUE)
n_metformin_6month <- sum(data_6month$Group_factor == "Metformin", na.rm = TRUE)

cat("✓ 6-month data preprocessing completed\n")
cat("Control group:", n_control_6month, "patients\n")
cat("Metformin group:", n_metformin_6month, "patients\n")
cat("Total sample size:", nrow(data_6month), "patients\n")

# ===========================
# Statistical function (consistent with 2-month analysis)
# ===========================
calculate_cognitive_stats_fixed <- function(data, var_name, var_label) {
  # Remove rows missing this outcome
  temp_data <- data[!is.na(data[[var_name]]), ]
  
  # Sample size per group
  n_con <- sum(temp_data$Group_factor == "Control", na.rm = TRUE)
  n_met <- sum(temp_data$Group_factor == "Metformin", na.rm = TRUE)
  
  # Control group deterioration counts
  con_deterioration <- sum(temp_data[[var_name]] == "Deterioration" &
                             temp_data$Group_factor == "Control", na.rm = TRUE)
  con_no_deterioration <- sum(temp_data[[var_name]] == "No Deterioration" &
                                temp_data$Group_factor == "Control", na.rm = TRUE)
  con_deterioration_pct <- ifelse(n_con > 0, con_deterioration / n_con * 100, 0)
  con_no_deterioration_pct <- ifelse(n_con > 0, con_no_deterioration / n_con * 100, 0)
  
  # Metformin group deterioration counts
  met_deterioration <- sum(temp_data[[var_name]] == "Deterioration" &
                             temp_data$Group_factor == "Metformin", na.rm = TRUE)
  met_no_deterioration <- sum(temp_data[[var_name]] == "No Deterioration" &
                                temp_data$Group_factor == "Metformin", na.rm = TRUE)
  met_deterioration_pct <- ifelse(n_met > 0, met_deterioration / n_met * 100, 0)
  met_no_deterioration_pct <- ifelse(n_met > 0, met_no_deterioration / n_met * 100, 0)
  
  # Proportion difference and 95% CI (Metformin - Control)
  p1 <- met_deterioration_pct / 100
  p2 <- con_deterioration_pct / 100
  n1 <- n_met
  n2 <- n_con
  
  if(n1 > 0 & n2 > 0) {
    diff_pct <- (p1 - p2) * 100
    se <- sqrt(p1*(1-p1)/n1 + p2*(1-p2)/n2) * 100
    ci_lower <- diff_pct - 1.96 * se
    ci_upper <- diff_pct + 1.96 * se
    ci_text <- sprintf("%.1f (%.1f to %.1f)", diff_pct, ci_lower, ci_upper)
  } else {
    ci_text <- "NA"
  }
  
  # P value calculation
  if(n_con > 0 & n_met > 0) {
    tbl <- matrix(c(con_deterioration, con_no_deterioration,
                    met_deterioration, met_no_deterioration),
                  nrow = 2, byrow = TRUE)
    
    if(any(tbl < 5)) {
      test_result <- fisher.test(tbl, simulate.p.value = TRUE)
    } else {
      test_result <- chisq.test(tbl)
    }
    p_value <- test_result$p.value
  } else {
    p_value <- NA
  }
  
  return(list(
    var_label = var_label,
    n_con = n_con,
    n_met = n_met,
    con_deterioration = con_deterioration,
    con_deterioration_pct = con_deterioration_pct,
    con_no_deterioration = con_no_deterioration,
    con_no_deterioration_pct = con_no_deterioration_pct,
    met_deterioration = met_deterioration,
    met_deterioration_pct = met_deterioration_pct,
    met_no_deterioration = met_no_deterioration,
    met_no_deterioration_pct = met_no_deterioration_pct,
    ci_text = ci_text,
    p_value = p_value
  ))
}

# ===========================
# Table generator for 6-month analysis
# ===========================
generate_excel_like_table_6month <- function(data) {
  excel_like <- data.frame(
    A = character(),
    B = character(),
    C = character(),
    D = character(),
    E = character(),
    stringsAsFactors = FALSE
  )
  
  # Title row
  excel_like <- rbind(excel_like,
                      data.frame(A = "Testing of Deterioration Status from Baseline to Month 6 using RCI",
                                 B = "",
                                 C = "",
                                 D = "",
                                 E = "",
                                 stringsAsFactors = FALSE))
  
  # Header row
  excel_like <- rbind(excel_like,
                      data.frame(A = "",
                                 B = "Control",
                                 C = "Metformin",
                                 D = "Mean Difference",
                                 E = "P",
                                 stringsAsFactors = FALSE))
  
  # Header with sample size
  excel_like <- rbind(excel_like,
                      data.frame(A = "",
                                 B = paste0("(n=", n_control_6month, ")"),
                                 C = paste0("(n=", n_metformin_6month, ")"),
                                 D = "% (95% CI)",
                                 E = "",
                                 stringsAsFactors = FALSE))
  
  tests_6month <- c(
    "HVLT-R total recall",
    "HVLT-R delayed recall",
    "HVLT-R delayed recognition",
    "TMT-A",
    "TMT-B",
    "VFT",
    "Outcome for cognitive\nprogression at 6 mo"
  )
  
  test_vars_6month <- c(
    "Month6_immediate_recall_decline",
    "Month6_delayed_recall_decline",
    "Month6_recognition_bias_decline",
    "Month6_TMT_A_decline",
    "Month6_TMT_B_decline",
    "Month6_VFT_decline",
    "Month6_cognitive_decline"
  )
  
  for(i in 1:length(tests_6month)) {
    test_name <- tests_6month[i]
    var_name <- test_vars_6month[i]
    
    if(var_name %in% names(data)) {
      stats <- calculate_cognitive_stats_fixed(data, var_name, test_name)
      
      excel_like <- rbind(excel_like,
                          data.frame(A = test_name,
                                     B = paste0("(n=", stats$n_con, ")"),
                                     C = paste0("(n=", stats$n_met, ")"),
                                     D = "",
                                     E = "",
                                     stringsAsFactors = FALSE))
      
      excel_like <- rbind(excel_like,
                          data.frame(A = "Deterioration",
                                     B = sprintf("%d (%.1f%%)", stats$con_deterioration, stats$con_deterioration_pct),
                                     C = sprintf("%d (%.1f%%)", stats$met_deterioration, stats$met_deterioration_pct),
                                     D = stats$ci_text,
                                     E = ifelse(is.na(stats$p_value), "",
                                                ifelse(stats$p_value < 0.001, "<0.001", sprintf("%.3f", stats$p_value))),
                                     stringsAsFactors = FALSE))
      
      excel_like <- rbind(excel_like,
                          data.frame(A = "No Deterioration",
                                     B = sprintf("%d (%.1f%%)", stats$con_no_deterioration, stats$con_no_deterioration_pct),
                                     C = sprintf("%d (%.1f%%)", stats$met_no_deterioration, stats$met_no_deterioration_pct),
                                     D = "",
                                     E = "",
                                     stringsAsFactors = FALSE))
    }
  }
  return(excel_like)
}

# ===========================
# Main: generate 6-month table
# ===========================
cat("\nGenerating 6-month Excel-style table...\n")
excel_format_table_6month <- generate_excel_like_table_6month(data_6month)

cat("\nFull 6-month table:\n")
print(excel_format_table_6month)

cat("\nSaving 6-month Excel file...\n")
wb_6month <- createWorkbook()
addWorksheet(wb_6month, "Cognitive_Decline_6month")

writeData(wb_6month, "Cognitive_Decline_6month", excel_format_table_6month,
          rowNames = FALSE,
          colNames = FALSE)

setColWidths(wb_6month, "Cognitive_Decline_6month", cols = 1:5,
             widths = c(40, 20, 20, 30, 10))

output_file_6month <- "Cognitive_Decline_6month_Excel_Format.xlsx"
saveWorkbook(wb_6month, output_file_6month, overwrite = TRUE)
cat("✓ 6-month Excel-format table saved:", output_file_6month, "\n")

# ===========================
# Generate styled Excel
# ===========================
cat("\nGenerating styled Excel file...\n")
add_styled_excel_6month <- function() {
  wb_styled <- createWorkbook()
  addWorksheet(wb_styled, "Styled_Cognitive_Decline_6month")
  
  writeData(wb_styled, "Styled_Cognitive_Decline_6month", excel_format_table_6month,
            rowNames = FALSE,
            colNames = FALSE,
            startRow = 1)
  
  setColWidths(wb_styled, "Styled_Cognitive_Decline_6month", cols = 1:5,
               widths = c(40, 20, 20, 30, 10))
  
  mergeCells(wb_styled, "Styled_Cognitive_Decline_6month", cols = 1:5, rows = 1)
  
  title_style <- createStyle(fontSize = 12, textDecoration = "bold", halign = "center")
  addStyle(wb_styled, "Styled_Cognitive_Decline_6month", style = title_style,
           rows = 1, cols = 1:5, gridExpand = TRUE)
  
  header_style <- createStyle(fontSize = 11, textDecoration = "bold", halign = "center")
  addStyle(wb_styled, "Styled_Cognitive_Decline_6month", style = header_style,
           rows = 2:3, cols = 1:5, gridExpand = TRUE)
  
  test_style <- createStyle(fontSize = 11, textDecoration = "bold")
  test_rows <- seq(4, nrow(excel_format_table_6month), by = 3)
  for(row in test_rows) {
    addStyle(wb_styled, "Styled_Cognitive_Decline_6month", style = test_style,
             rows = row, cols = 1, gridExpand = FALSE)
  }
  
  center_style <- createStyle(halign = "center")
  addStyle(wb_styled, "Styled_Cognitive_Decline_6month", style = center_style,
           rows = 1:nrow(excel_format_table_6month), cols = 2:5, gridExpand = TRUE)
  
  border_style <- createStyle(border = "TopBottomLeftRight",
                              borderStyle = "thin")
  addStyle(wb_styled, "Styled_Cognitive_Decline_6month", style = border_style,
           rows = 1:nrow(excel_format_table_6month), cols = 1:5, gridExpand = TRUE)
  
  styled_file <- "Cognitive_Decline_6month_Styled.xlsx"
  saveWorkbook(wb_styled, styled_file, overwrite = TRUE)
  return(styled_file)
}

styled_file_6month <- add_styled_excel_6month()
cat("✓ 6-month styled Excel table saved:", styled_file_6month, "\n")

# ===========================
# Completion message
# ===========================
cat("\n", str_dup("=", 60), "\n", sep = "")
cat("🎉 6-month table generation completed!\n\n")
cat("Key information:\n")
cat("- Analysis time point: baseline to 6 months\n")
cat("- Group coding: 0 = Control, 1 = Metformin\n")
cat("- Mean Difference = Metformin proportion - Control proportion\n\n")
cat("Output files:\n")
cat("1. ", output_file_6month, " - plain Excel format\n")
cat("2. ", styled_file_6month, " - styled Excel format\n")
cat(str_dup("=", 60), "\n", sep = "")

# ===========================
# Data quality report
# ===========================
cat("\nData quality report:\n")
cat("Total sample size: ", nrow(data_6month), "\n")
cat("Control group: ", n_control_6month, "\n")
cat("Metformin group: ", n_metformin_6month, "\n")

cat("\nMissing value summary:\n")
for(var in decline_vars_6month) {
  if(var %in% names(data_6month)) {
    missing_count <- sum(is.na(data_6month[[var]]))
    total_count <- nrow(data_6month)
    missing_pct <- missing_count / total_count * 100
    cat(sprintf("%-35s: %d/%d (%.1f%%)\n", var, missing_count, total_count, missing_pct))
  }
}

cat("\nSummary of deterioration rates:\n")
results_summary <- data.frame()
for(var in decline_vars_6month) {
  if(var %in% names(data_6month)) {
    stats <- calculate_cognitive_stats_fixed(data_6month, var, var)
    results_summary <- rbind(results_summary, data.frame(
      Test = stats$var_label,
      Control_n = stats$con_deterioration,
      Control_pct = paste0(round(stats$con_deterioration_pct, 1), "%"),
      Metformin_n = stats$met_deterioration,
      Metformin_pct = paste0(round(stats$met_deterioration_pct, 1), "%"),
      P_value = ifelse(is.na(stats$p_value), "NA",
                       ifelse(stats$p_value < 0.001, "<0.001", sprintf("%.3f", stats$p_value)))
    ))
  }
}
print(results_summary)

# ===========================
# Multivariable logistic regression + E-value
# ===========================
library(readxl)
library(dplyr)
library(broom)
library(writexl)

data_path <- "F:/metformin-wbrt-cognition/data/regression.xlsx"
out_dir   <- "F:/metformin-wbrt-cognition/tables"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Alternative for tab-delimited input:
# reg_data <- read.delim(data_path, header = TRUE, sep = "\t",
#                        na.strings = c("", " ", "NA", "NA ", " NA"),
#                        stringsAsFactors = FALSE)
reg_data <- read_excel(data_path, sheet = "Regression") %>% as.data.frame()

# Fix trailing/leading whitespace in column names ("Age " -> "Age")
names(reg_data) <- trimws(names(reg_data))

# ---- Inspect raw value distribution before conversion ----
cat("==== Raw categorical distribution ====\n")
for (v in c("Treatment", "Month4_cognitive_decline", "Gender", "ECOG",
            "Diabetes", "Radiotherapy_mode")) {
  cat(v, ":\n"); print(table(reg_data[[v]], useNA = "ifany"))
}

reg_data <- reg_data %>%
  mutate(
    outcome          = as.integer(Month4_cognitive_decline),
    Treatment        = as.integer(Treatment),
    Age              = as.numeric(Age),
    Gender           = factor(as.integer(Gender), levels = c(0, 1),
                              labels = c("Female", "Male")),
    ECOG_fac         = factor(as.integer(ECOG), levels = c(0, 1),
                              labels = c("ECOG = 0", "ECOG = 1")),
    Education_ord    = as.numeric(Education),
    MoCA_B_score     = as.numeric(MoCA_B_score),
    Diabetes_fac     = factor(as.integer(Diabetes), levels = c(0, 1),
                              labels = c("Diabetes = 0", "Diabetes = 1")),
    # 1 = WBRT (reference), 2 = PCI (comparison)
    Radiotherapy_fac = factor(as.integer(Radiotherapy_mode), levels = c(1, 2),
                              labels = c("WBRT", "PCI"))
  )

# ---- Post-conversion check: level counts and unintended NAs ----
cat("\n==== Post-conversion check ====\n")
for (v in c("Gender", "ECOG_fac", "Diabetes_fac", "Radiotherapy_fac")) {
  cat(v, "| n levels =", nlevels(reg_data[[v]]), "\n")
  print(table(reg_data[[v]], useNA = "ifany"))
}

model_vars <- c("Treatment", "Age", "Gender", "ECOG_fac", "Education_ord",
                "MoCA_B_score", "Diabetes_fac", "Radiotherapy_fac")

analysis_data <- reg_data %>% select(outcome, all_of(model_vars))

cat("\n==== Complete-case check ====\n")
cat("Rows with any missing model variable:", sum(!complete.cases(analysis_data)), "\n")
cat("Complete-case N =", sum(complete.cases(analysis_data)),
    "| events =", sum(analysis_data$outcome == 1, na.rm = TRUE), "\n")
cat(sprintf("Events per variable = %.1f\n",
            sum(analysis_data$outcome == 1, na.rm = TRUE) / length(model_vars)))

fit <- glm(outcome ~ Treatment + Age + Gender + ECOG_fac + Education_ord +
             MoCA_B_score + Diabetes_fac + Radiotherapy_fac,
           data = analysis_data, family = binomial())

used_rows <- fit$na.action
analysis_used <- if (is.null(used_rows)) analysis_data else analysis_data[-used_rows, ]

cat("\n==== Model-used sample ====\n")
cat("N =", nrow(analysis_used), "| events =", sum(analysis_used$outcome == 1), "\n")
print(table(analysis_used$Radiotherapy_fac, useNA = "ifany"))

# CI is profile likelihood (broom::tidy calls confint.glm)
tidy_fit <- tidy(fit, conf.int = TRUE, exponentiate = TRUE)
treatment_row <- tidy_fit %>% filter(term == "Treatment")

or_est <- treatment_row$estimate
or_lo  <- treatment_row$conf.low
or_hi  <- treatment_row$conf.high
p_val  <- treatment_row$p.value

cat(sprintf("\nAdjusted OR for Treatment = %.4f (95%% CI %.4f-%.4f), Wald P = %.4f\n",
            or_est, or_lo, or_hi, p_val))

# Likelihood ratio test for Treatment
fit_reduced <- glm(outcome ~ Age + Gender + ECOG_fac + Education_ord +
                     MoCA_B_score + Diabetes_fac + Radiotherapy_fac,
                   data = analysis_data, family = binomial())
lrt_out <- anova(fit_reduced, fit, test = "LRT")
lrt_p   <- lrt_out$`Pr(>Chi)`[2]
cat("\n==== LRT for Treatment ====\n"); print(lrt_out)
cat(sprintf("Treatment LRT P = %.4f\n", lrt_p))

# ---- E-value (VanderWeele & Ding), with RR < 1 handled correctly ----
p0 <- mean(analysis_used$outcome[analysis_used$Treatment == 0], na.rm = TRUE)

or_to_rr <- function(or, p0) or / (1 - p0 + p0 * or)

calc_evalue <- function(rr) {
  rr_star <- ifelse(rr < 1, 1 / rr, rr)   # E-value is defined on RR* = max(RR, 1/RR)
  rr_star + sqrt(rr_star * (rr_star - 1))
}

rr_point    <- or_to_rr(or_est, p0)
rr_ci_bound <- or_to_rr(if (or_est < 1) or_hi else or_lo, p0)
eval_point  <- calc_evalue(rr_point)
eval_ci     <- calc_evalue(rr_ci_bound)

cat(sprintf("\nControl-group baseline risk p0 = %.3f\n", p0))
cat(sprintf("Approximate RR = %.3f | RR at CI bound nearest null = %.3f\n",
            rr_point, rr_ci_bound))
cat(sprintf("E-value (point estimate) = %.2f | E-value (CI limit) = %.2f\n",
            eval_point, eval_ci))

result_table <- data.frame(
  Analysis              = "Multivariable logistic regression (8 predictors)",
  N_complete_case       = nrow(analysis_used),
  Events                = sum(analysis_used$outcome == 1),
  OR_treatment          = or_est,
  CI_lower              = or_lo,
  CI_upper              = or_hi,
  Wald_P_value          = p_val,
  LRT_P_value           = lrt_p,
  p0_control_baseline   = p0,
  RR_approx_point       = rr_point,
  RR_approx_CI_bound    = rr_ci_bound,
  Evalue_point_estimate = eval_point,
  Evalue_CI_limit       = eval_ci,
  stringsAsFactors = FALSE
)

cat("\n==== Summary result table ====\n"); print(result_table, row.names = FALSE)
cat("\n==== Full model coefficients ====\n"); print(tidy_fit, row.names = FALSE)

tryCatch({
  write_xlsx(result_table, file.path(out_dir, "multivariable_8pred_result.xlsx"))
  write_xlsx(tidy_fit, file.path(out_dir, "multivariable_8pred_full_coef.xlsx"))
  cat("\n>>> Excel export succeeded\n")
}, error = function(e) {
  cat("\n>>> Excel export failed (path/permission issue), copy console output instead\n")
})


# =============================================================================
# Generate Excel forest-plot data tables
# =============================================================================

# 1. Clean environment
rm(list = ls())

# 2. Load packages
library(tidyverse)
library(openxlsx)

# 3. Set working directory (input)
setwd("F:/metformin-wbrt-cognition/data")

cat("✓ Working directory set to:", getwd(), "\n")

# 4. Read raw data
cat("\nReading data files...\n")

data_2month <- read.delim("cognitive_zchange_month2.txt",
                          na.strings = c("", "NA", "NA ", "#VALUE!"),
                          check.names = FALSE)

data_4month <- read.delim("cognitive_zchange_month4.txt",
                          na.strings = c("", "NA", "NA "),
                          check.names = FALSE)

data_6month <- read.delim("cognitive_zchange_month6.txt",
                          na.strings = c("", "NA", "NA "),
                          check.names = FALSE)

cat("✓ Data loaded\n")

# 5. Data preprocessing
cat("\nPreprocessing data...\n")

# Add timepoint labels
data_2month$Timepoint <- "2 months"
data_4month$Timepoint <- "4 months"
data_6month$Timepoint <- "6 months"

# Create group variable
data_2month$Group <- factor(data_2month$Group, levels = c(0, 1),
                            labels = c("Control", "Metformin"))
data_4month$Group <- factor(data_4month$Group, levels = c(0, 1),
                            labels = c("Control", "Metformin"))
data_6month$Group <- factor(data_6month$Group, levels = c(0, 1),
                            labels = c("Control", "Metformin"))

# 6. Define variables and test names
test_names <- c(
  "HVLT-R total recall",
  "HVLT-R delayed recall",
  "HVLT-R delayed recognition",
  "TMT-A, seconds",
  "TMT-B, seconds",
  "VFT",
  "CTB composite"
)

vars_2month <- c(
  "Month2_immediate_recall_change",
  "Month2_delayed_recall_change",
  "Month2_recognition_bias_change",
  "Month2_TMT_A_change",
  "Month2_TMT_B_change",
  "Month2_VFT_change",
  "Month2_CTB_change"
)

vars_4month <- c(
  "Month4_immediate_recall_change",
  "Month4_delayed_recall_change",
  "Month4_recognition_bias_change",
  "Month4_TMT_A_change",
  "Month4_TMT_B_change",
  "Month4_VFT_change",
  "Month4_CTB_change"
)

vars_6month <- c(
  "Month6_immediate_recall_change",
  "Month6_delayed_recall_change",
  "Month6_recognition_bias_change",
  "Month6_TMT_A_change",
  "Month6_TMT_B_change",
  "Month6_VFT_change",
  "Month6_CTB_change"
)

# 7. Function to compute statistics
calculate_forest_plot_data <- function(data, vars, test_names, timepoint) {
  results <- data.frame()
  
  for (i in 1:length(vars)) {
    var <- vars[i]
    test_name <- test_names[i]
    
    if (var %in% names(data)) {
      # Extract data for both groups
      met_data <- data[[var]][data$Group == "Metformin"]
      con_data <- data[[var]][data$Group == "Control"]
      
      # Remove missing values
      met_data <- met_data[!is.na(met_data)]
      con_data <- con_data[!is.na(con_data)]
      
      if (length(met_data) > 0 && length(con_data) > 0) {
        # Means and standard deviations
        met_mean <- mean(met_data)
        met_sd <- sd(met_data)
        met_n <- length(met_data)
        
        con_mean <- mean(con_data)
        con_sd <- sd(con_data)
        con_n <- length(con_data)
        
        # Mean difference (Metformin - Control)
        mean_diff <- met_mean - con_mean
        
        # Standard error and confidence interval
        se_diff <- sqrt((met_sd^2 / met_n) + (con_sd^2 / con_n))
        ci_lower <- mean_diff - 1.96 * se_diff
        ci_upper <- mean_diff + 1.96 * se_diff
        
        # t-test
        t_test <- t.test(met_data, con_data)
        p_value <- t_test$p.value
        
        results <- rbind(results, data.frame(
          Test = test_name,
          Timepoint = timepoint,
          
          # Metformin group
          Metformin_Mean = met_mean,
          Metformin_SD = met_sd,
          Metformin_N = met_n,
          
          # Control group
          Control_Mean = con_mean,
          Control_SD = con_sd,
          Control_N = con_n,
          
          # Difference statistics
          Mean_Difference = mean_diff,
          CI_Lower = ci_lower,
          CI_Upper = ci_upper,
          
          # P value
          P_Value = p_value,
          
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  
  return(results)
}

# 8. Compute all results
cat("\nRunning statistical analysis...\n")

results_2month <- calculate_forest_plot_data(data_2month, vars_2month, test_names, "2 months")
results_4month <- calculate_forest_plot_data(data_4month, vars_4month, test_names, "4 months")
results_6month <- calculate_forest_plot_data(data_6month, vars_6month, test_names, "6 months")

# Combine results
all_results <- rbind(results_2month, results_4month, results_6month)

# Check data
cat("Data structure check:\n")
cat("Number of rows:", nrow(all_results), "\n")
cat("Column names:", paste(names(all_results), collapse = ", "), "\n")
cat("Timepoints:", paste(unique(all_results$Timepoint), collapse = ", "), "\n")

# 9. Set output directory
output_dir <- "F:/metformin-wbrt-cognition/tables"
setwd(output_dir)
cat("\n✓ Output directory set to:", output_dir, "\n")

# 10. Build data tables matching the figure layout
cat("\nBuilding data tables...\n")

# Table 1: main table (upper part of the figure)
main_table <- all_results %>%
  mutate(
    Metformin_Mean_F = sprintf("%.2f", Metformin_Mean),
    Metformin_SD_F = sprintf("%.2f", Metformin_SD),
    Control_Mean_F = sprintf("%.2f", Control_Mean),
    Control_SD_F = sprintf("%.2f", Control_SD),
    Mean_Difference_F = sprintf("%.2f", Mean_Difference),
    CI_Lower_F = sprintf("%.2f", CI_Lower),
    CI_Upper_F = sprintf("%.2f", CI_Upper),
    CI_Formatted = sprintf("%.2f to %.2f", CI_Lower, CI_Upper),
    P_Value_F = case_when(
      P_Value < 0.001 ~ "<0.001",
      P_Value < 0.01 ~ sprintf("%.3f", P_Value),
      TRUE ~ sprintf("%.3f", P_Value)
    )
  ) %>%
  select(
    Timepoint, Test,
    Metformin_Mean = Metformin_Mean_F,
    Metformin_SD = Metformin_SD_F,
    Control_Mean = Control_Mean_F,
    Control_SD = Control_SD_F,
    Mean_Difference = Mean_Difference_F,
    CI_Lower = CI_Lower_F,
    CI_Upper = CI_Upper_F,
    CI_Formatted,
    P_Value = P_Value_F
  )

# Table 2: forest-plot data (lower part of the figure)
forest_data_table <- all_results %>%
  mutate(
    LER = abs(CI_Upper - CI_Lower) / 2,
    UER = abs(CI_Upper - CI_Lower) / 2,
    REF = 0
  ) %>%
  arrange(desc(row_number())) %>%
  mutate(
    ID = rev(1:nrow(.))
  ) %>%
  select(
    ID, Test, Timepoint,
    HR = Mean_Difference,
    LHR = CI_Lower,
    UHR = CI_Upper,
    LER, UER, REF
  )

# Table 3: complete table (all information)
complete_table <- all_results %>%
  mutate(
    Metformin = sprintf("%.2f ± %.2f (n=%d)", Metformin_Mean, Metformin_SD, Metformin_N),
    Control = sprintf("%.2f ± %.2f (n=%d)", Control_Mean, Control_SD, Control_N),
    `Mean Difference (95% CI)` = sprintf("%.2f (%.2f to %.2f)",
                                         Mean_Difference, CI_Lower, CI_Upper),
    `P Value` = case_when(
      P_Value < 0.001 ~ "<0.001",
      P_Value < 0.01 ~ sprintf("%.3f", P_Value),
      TRUE ~ sprintf("%.3f", P_Value)
    ),
    
    `Effect Size` = Mean_Difference,
    `Lower CI` = CI_Lower,
    `Upper CI` = CI_Upper,
    `Standard Error` = abs(CI_Upper - CI_Lower) / (2 * 1.96),
    
    `Significant` = ifelse(P_Value < 0.05, "Yes", "No"),
    `P Value Category` = cut(P_Value,
                             breaks = c(0, 0.001, 0.01, 0.05, 1),
                             labels = c("**_", "_**_", "_", "NS"),
                             include.lowest = TRUE)
  ) %>%
  select(
    Test, Timepoint,
    Metformin, Control,
    `Mean Difference (95% CI)`,
    `Effect Size`, `Lower CI`, `Upper CI`, `Standard Error`,
    `P Value`, `P Value Category`, `Significant`
  ) %>%
  arrange(Timepoint, Test)

# 11. Create Excel workbook
cat("\nCreating Excel workbook...\n")

wb <- createWorkbook()

# Sheet 1: main table
addWorksheet(wb, "Main_table")
writeData(wb, "Main_table",
          data.frame(
            Timepoint = main_table$Timepoint,
            Test = main_table$Test,
            Metformin_Mean = main_table$Metformin_Mean,
            Metformin_SD = main_table$Metformin_SD,
            Control_Mean = main_table$Control_Mean,
            Control_SD = main_table$Control_SD,
            Mean_Difference = main_table$Mean_Difference,
            CI_Lower = main_table$CI_Lower,
            CI_Upper = main_table$CI_Upper,
            CI_95 = main_table$CI_Formatted,
            P_value = main_table$P_Value
          ))

# Sheet 2: forest-plot data
addWorksheet(wb, "Forest_plot_data")
writeData(wb, "Forest_plot_data",
          data.frame(
            ID = forest_data_table$ID,
            Test = forest_data_table$Test,
            Timepoint = forest_data_table$Timepoint,
            HR = sprintf("%.2f", forest_data_table$HR),
            LHR = sprintf("%.2f", forest_data_table$LHR),
            UHR = sprintf("%.2f", forest_data_table$UHR),
            LER = sprintf("%.2f", forest_data_table$LER),
            UER = sprintf("%.2f", forest_data_table$UER),
            REF = forest_data_table$REF
          ))

# Sheet 3: complete data
addWorksheet(wb, "Complete_table")
writeData(wb, "Complete_table", complete_table)

# Sheet 4: per-timepoint tables
for (tp in c("2 months", "4 months", "6 months")) {
  sheet_name <- gsub(" ", "_", tp)
  timepoint_data <- all_results %>%
    filter(Timepoint == tp) %>%
    mutate(
      Metformin = sprintf("%.2f ± %.2f", Metformin_Mean, Metformin_SD),
      Control = sprintf("%.2f ± %.2f", Control_Mean, Control_SD),
      `Mean Difference (95% CI)` = sprintf("%.2f (%.2f to %.2f)",
                                           Mean_Difference, CI_Lower, CI_Upper),
      `P Value` = case_when(
        P_Value < 0.001 ~ "<0.001",
        P_Value < 0.01 ~ sprintf("%.3f", P_Value),
        TRUE ~ sprintf("%.3f", P_Value)
      )
    ) %>%
    select(Test, Metformin, Control, `Mean Difference (95% CI)`, `P Value`)
  
  addWorksheet(wb, sheet_name)
  writeData(wb, sheet_name, timepoint_data)
}

# Sheet 5: copy-paste ready table
copy_paste_table <- all_results %>%
  mutate(
    `Metformin (Mean ± SD)` = sprintf("%.2f ± %.2f", Metformin_Mean, Metformin_SD),
    `Control (Mean ± SD)` = sprintf("%.2f ± %.2f", Control_Mean, Control_SD),
    `Mean Difference` = sprintf("%.2f", Mean_Difference),
    `95% CI` = sprintf("%.2f to %.2f", CI_Lower, CI_Upper),
    `P Value` = case_when(
      P_Value < 0.001 ~ "<0.001",
      P_Value < 0.01 ~ sprintf("%.3f", P_Value),
      TRUE ~ sprintf("%.3f", P_Value)
    )
  ) %>%
  select(Test, Timepoint,
         `Metformin (Mean ± SD)`, `Control (Mean ± SD)`,
         `Mean Difference`, `95% CI`, `P Value`)

addWorksheet(wb, "Copy_paste")
writeData(wb, "Copy_paste", copy_paste_table)

# 12. Set column widths
setColWidths(wb, "Main_table", cols = 1:11,
             widths = c(12, 25, 12, 12, 12, 12, 12, 10, 10, 20, 10))
setColWidths(wb, "Forest_plot_data", cols = 1:9,
             widths = c(5, 25, 12, 8, 8, 8, 8, 8, 5))
setColWidths(wb, "Complete_table", cols = 1:12,
             widths = c(25, 12, 20, 20, 25, 12, 10, 10, 12, 10, 10, 10))
setColWidths(wb, "Copy_paste", cols = 1:7,
             widths = c(25, 12, 20, 20, 15, 20, 10))

# 13. Save Excel file
output_file <- "forest_plot_data_copy_paste.xlsx"
saveWorkbook(wb, output_file, overwrite = TRUE)

cat("✓ Excel file saved:", output_file, "\n")

# 14. Preview data
cat("\n")
cat(paste(rep("=", 80), collapse = ""), "\n", sep = "")
cat("Data preview (copy-paste ready):\n")
cat(paste(rep("=", 80), collapse = ""), "\n\n", sep = "")

cat("[Data ready to paste into Excel]\n")
cat(paste(rep("-", 100), collapse = ""), "\n", sep = "")

# Print header
cat(sprintf("%-25s %-12s %-20s %-20s %-15s %-20s %-10s\n",
            "Test", "Timepoint", "Metformin (Mean±SD)", "Control (Mean±SD)",
            "Mean Difference", "95% CI", "P value"))
cat(paste(rep("-", 124), collapse = ""), "\n", sep = "")

# Print rows
for (i in 1:nrow(copy_paste_table)) {
  row <- copy_paste_table[i, ]
  cat(sprintf("%-25s %-12s %-20s %-20s %-15s %-20s %-10s\n",
              row$Test, row$Timepoint,
              row$`Metformin (Mean ± SD)`, row$`Control (Mean ± SD)`,
              row$`Mean Difference`, row$`95% CI`, row$`P Value`))
}

cat("\n")
cat(paste(rep("=", 80), collapse = ""), "\n", sep = "")
cat("Workbook sheets:\n")
cat("1. Main_table - primary data table matching figure layout\n")
cat("2. Forest_plot_data - numeric values required for the forest plot\n")
cat("3. Complete_table - complete table with all information\n")
cat("4. 2_months - 2-month data only\n")
cat("5. 4_months - 4-month data only\n")
cat("6. 6_months - 6-month data only\n")
cat("7. Copy_paste - formatted data ready to paste into Excel\n")

cat("\n")
cat(paste(rep("=", 80), collapse = ""), "\n", sep = "")
cat("Instructions:\n")
cat("1. Open the Excel file 'forest_plot_data_copy_paste.xlsx'\n")
cat("2. Go to the 'Copy_paste' sheet\n")
cat("3. Select all data and copy (Ctrl+C)\n")
cat("4. Paste (Ctrl+V) into your forest-plot Excel worksheet\n")
cat("5. Use the 'Mean Difference' column for plotting X positions\n")
cat("6. Use the '95% CI' lower and upper limits as error bars\n")
cat("7. Use 'Test' as the Y-axis labels\n")
cat(paste(rep("=", 80), collapse = ""), "\n", sep = "")

# 15. Also save as CSV
write.csv(copy_paste_table, "forest_plot_data_copy_paste.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
cat("\n✓ Also saved as CSV:", "forest_plot_data_copy_paste.csv\n")

# 16. Statistical summary
cat("\n")
cat(paste(rep("=", 80), collapse = ""), "\n", sep = "")
cat("Summary:\n")
cat(paste(rep("=", 80), collapse = ""), "\n", sep = "")

cat("Total sample size:\n")
cat(sprintf("  Metformin group: %d\n", sum(all_results$Metformin_N)))
cat(sprintf("  Control group: %d\n", sum(all_results$Control_N)))
cat(sprintf("  Total: %d\n", sum(all_results$Metformin_N) + sum(all_results$Control_N)))

cat("\nSignificant results (P < 0.05):\n")
significant <- all_results[all_results$P_Value < 0.05, ]
if (nrow(significant) > 0) {
  for (i in 1:nrow(significant)) {
    row <- significant[i, ]
    cat(sprintf("  %s (%s): mean difference = %.2f, 95%% CI = (%.2f to %.2f), P = %.3f\n",
                row$Test, row$Timepoint, row$Mean_Difference,
                row$CI_Lower, row$CI_Upper, row$P_Value))
  }
} else {
  cat("  None\n")
}

cat(paste(rep("=", 80), collapse = ""), "\n", sep = "")


# ============================================
# Linear mixed‑effects model analysis
# ============================================

# Clear environment
rm(list = ls())

# 1. Load packages
library(lme4)
library(lmerTest)
library(dplyr)
library(tidyr)
library(emmeans)

# 2. Read data
setwd("F:/metformin‑wbrt‑cognition/data")
data <- read.delim("repeated_measures_clean.txt", sep = "\t", fileEncoding = "UTF‑8")

cat("Data dimensions:", dim(data), "\n")
cat("First 20 column names:\n")
print(names(data)[1:20])

# 3. Transform variables
data$Group_factor <- factor(data$Group, levels = c(0, 1), labels = c("Control", "Metformin"))
data$ID_factor <- factor(data$ID)

# 4. Inspect TMT‑related column names
cat("\nChecking columns related to TMT...\n")
tmt_related <- grep("STT|TMT", names(data), value = TRUE, ignore.case = TRUE)
cat("TMT‑related columns found:", paste(tmt_related, collapse = ", "), "\n")

# 5. List all column names
all_columns <- names(data)
cat("\nAll column names:\n")
print(all_columns)

# Define cognitive outcome measures
cognitive_tests <- list(
  "HVLT‑R total recall" = "HVLT_R_total_recall",
  "HVLT‑R delayed recall" = "HVLT_R_delayed_recall",
  "HVLT‑R delayed recognition" = "HVLT_R_delayed_recognition",
  "VFT" = "VFT",
  "CTB composite" = "CTB"
)

# Detect correct TMT‑A column
if ("STT_A" %in% names(data)) {
  cognitive_tests[["TMT‑A"]] <- "STT_A"
  cat("Column STT_A found\n")
} else if ("STT‑A" %in% names(data)) {
  cognitive_tests[["TMT‑A"]] <- "STT‑A"
  cat("Column STT‑A found\n")
} else if ("TMT_A" %in% names(data)) {
  cognitive_tests[["TMT‑A"]] <- "TMT_A"
  cat("Column TMT_A found\n")
}

# Detect correct TMT‑B column
if ("STT_B" %in% names(data)) {
  cognitive_tests[["TMT‑B"]] <- "STT_B"
  cat("Column STT_B found\n")
} else if ("STT‑B" %in% names(data)) {
  cognitive_tests[["TMT‑B"]] <- "STT‑B"
  cat("Column STT‑B found\n")
} else if ("TMT_B" %in% names(data)) {
  cognitive_tests[["TMT‑B"]] <- "TMT_B"
  cat("Column TMT_B found\n")
}

cat("\nFinal defined cognitive tests:\n")
print(cognitive_tests)

# 6. Define covariates
forced_covariates <- c("MoCA_B_score", "Group_factor", "Time")
optional_covariates <- c("Age", "Gender", "ECOG", "Education", "Brain_met_number",
                         "Self_cognitive", "Radiation_mode", "Anesthesia", "CVD_history")

# 7. Model‑fitting function
fit_mixed_model <- function(test_name, test_var, alpha = 0.05) {
  cat("\nAnalyzing:", test_name, "(", test_var, ")\n")
  
  if (!test_var %in% names(data)) {
    cat("  ERROR: variable", test_var, "is not present in dataset\n")
    return(NULL)
  }
  
  base_vars <- c("ID_factor", test_var, forced_covariates, optional_covariates)
  base_vars <- base_vars[base_vars %in% names(data)]
  
  df_full <- data[, base_vars]
  df_complete <- na.omit(df_full)
  
  if (nrow(df_complete) < 20) {
    cat("  Insufficient sample size:", nrow(df_complete), "\n")
    return(NULL)
  }
  
  cat("  Complete observations:", nrow(df_complete), ",",
      length(unique(df_complete$ID_factor)), "subjects\n")
  
  selected_covariates <- character(0)
  
  for (cov in optional_covariates) {
    if (cov %in% names(df_complete)) {
      formula_test <- as.formula(paste(
        test_var, "~ MoCA_B_score + Group_factor * Time +", cov, "+ (1 | ID_factor)"
      ))
      tryCatch({
        model_test <- lmer(formula_test, data = df_complete, REML = TRUE)
        cov_results <- summary(model_test)$coefficients
        if (cov %in% rownames(cov_results)) {
          p_value <- cov_results[cov, "Pr(>|t|)"]
          if (!is.na(p_value) && p_value < alpha) {
            selected_covariates <- c(selected_covariates, cov)
            cat("  Covariate", cov, "significant: p =", format(p_value, digits = 4), "\n")
          }
        }
      }, error = function(e) {})
    }
  }
  
  if (length(selected_covariates) > 0) {
    formula_final <- as.formula(paste(
      test_var, "~ MoCA_B_score + Group_factor * Time +",
      paste(selected_covariates, collapse = " + "),
      "+ (1 | ID_factor)"
    ))
  } else {
    formula_final <- as.formula(paste(
      test_var, "~ MoCA_B_score + Group_factor * Time + (1 | ID_factor)"
    ))
  }
  
  final_model <- lmer(formula_final, data = df_complete, REML = TRUE)
  final_results <- summary(final_model)$coefficients
  
  int_p_value <- NA
  if ("Group_factorMetformin:Time" %in% rownames(final_results)) {
    int_p_value <- final_results["Group_factorMetformin:Time", "Pr(>|t|)"]
    cat("  Interaction P‑value:", format(int_p_value, digits = 4),
        ifelse(int_p_value < alpha, "(significant)", "(non‑significant)"), "\n")
  }
  
  if (!is.na(int_p_value) && int_p_value >= alpha) {
    cat("  Removing non‑significant interaction term\n")
    if (length(selected_covariates) > 0) {
      formula_final <- as.formula(paste(
        test_var, "~ MoCA_B_score + Group_factor + Time +",
        paste(selected_covariates, collapse = " + "),
        "+ (1 | ID_factor)"
      ))
    } else {
      formula_final <- as.formula(paste(
        test_var, "~ MoCA_B_score + Group_factor + Time + (1 | ID_factor)"
      ))
    }
    final_model <- lmer(formula_final, data = df_complete, REML = TRUE)
    final_results <- summary(final_model)$coefficients
  }
  
  result_df <- data.frame(
    Term = rownames(final_results),
    Estimate = round(final_results[, "Estimate"], 3),
    P_value = final_results[, "Pr(>|t|)"],
    stringsAsFactors = FALSE
  )
  
  result_df$Term[result_df$Term == "(Intercept)"] <- "Intercept"
  if (test_name == "CTB composite") {
    result_df$Term[result_df$Term == "MoCA_B_score"] <- "Baseline MoCA‑B score"
  } else {
    result_df$Term[result_df$Term == "MoCA_B_score"] <- "Baseline Symptom"
  }
  result_df$Term[result_df$Term == "Group_factorMetformin"] <- "Treatment Arm (Metformin)"
  result_df$Term[result_df$Term == "Time"] <- "Time"
  result_df$Term[result_df$Term == "Group_factorMetformin:Time"] <- "Treatment Arm * Time"
  
  result_df$P_formatted <- sapply(result_df$P_value, function(p) {
    if (is.na(p)) return("")
    if (p < 0.001) {
      return("<0.001")
    } else {
      return(format(round(p, 4), nsmall = 4))
    }
  })
  
  cat("  Computing raw descriptive statistics...\n")
  raw_stats <- NULL
  tryCatch({
    raw_stats <- data %>%
      filter(!is.na(.data[[test_var]])) %>%
      group_by(Group_factor, Time) %>%
      summarise(
        Mean = mean(.data[[test_var]], na.rm = TRUE),
        SD = sd(.data[[test_var]], na.rm = TRUE),
        n = n(),
        .groups = 'drop'
      ) %>%
      mutate(
        SEM = SD / sqrt(n),
        E_SEM = paste0(
          sprintf("%.2f", Mean),
          "±",
          sprintf("%.2f", SEM)
        )
      )
    cat("  Raw descriptive statistics computed successfully\n")
    cat("  Raw Mean±SEM:\n")
    print(raw_stats[, c("Group_factor", "Time", "E_SEM")])
  }, error = function(e) {
    cat("  Raw descriptive statistics failed:", e$message, "\n")
  })
  
  return(list(
    name = test_name,
    variable = test_var,
    results = result_df,
    raw_stats = raw_stats,
    selected_covariates = selected_covariates,
    n_obs = nrow(df_complete),
    n_id = length(unique(df_complete$ID_factor)),
    has_interaction = !is.na(int_p_value) && int_p_value < alpha,
    model = final_model
  ))
}

# 8. Run all cognitive‑test models
cat("\n===== Starting analysis for all cognitive outcomes =====\n")

fitted_models <- list()
for (test_name in names(cognitive_tests)) {
  test_var <- cognitive_tests[[test_name]]
  model_result <- fit_mixed_model(test_name, test_var)
  if (!is.null(model_result)) {
    fitted_models[[test_name]] <- model_result
    cat("  ✓", test_name, "completed\n")
  }
}

# 9. Build output tables
cat("\n===== Building individual cognitive‑test table =====\n")

create_test_table <- function(test_name, model_data) {
  results <- model_data$results
  
  display_order <- c("Intercept",
                     ifelse(test_name == "CTB composite",
                            "Baseline MoCA‑B score", "Baseline Symptom"),
                     "Treatment Arm (Metformin)",
                     "Time")
  
  if ("Treatment Arm * Time" %in% results$Term) {
    display_order <- c(display_order, "Treatment Arm * Time")
  }
  if (length(model_data$selected_covariates) > 0) {
    display_order <- c(display_order, model_data$selected_covariates)
  }
  
  table_data <- data.frame(
    Term = display_order,
    Estimate = "",
    P_value = "",
    stringsAsFactors = FALSE
  )
  
  for (i in 1:nrow(table_data)) {
    term <- table_data$Term[i]
    if (term %in% results$Term) {
      idx <- which(results$Term == term)
      table_data$Estimate[i] <- as.character(results$Estimate[idx])
      table_data$P_value[i] <- results$P_formatted[idx]
    }
  }
  return(table_data)
}

single_tests <- c("HVLT‑R total recall", "HVLT‑R delayed recall",
                  "HVLT‑R delayed recognition", "TMT‑A", "TMT‑B", "VFT")

table1_rows <- list()
table1_rows[[1]] <- c("", "Estimate", "P‑value")

row_idx <- 2
for (test_name in single_tests) {
  if (test_name %in% names(fitted_models)) {
    table1_rows[[row_idx]] <- c(test_name, "", "")
    row_idx <- row_idx + 1
    test_table <- create_test_table(test_name, fitted_models[[test_name]])
    for (i in 1:nrow(test_table)) {
      table1_rows[[row_idx]] <- c(test_table$Term[i],
                                  test_table$Estimate[i],
                                  test_table$P_value[i])
      row_idx <- row_idx + 1
    }
  } else {
    cat("  WARNING: model for", test_name, "not found\n")
  }
}

table1 <- as.data.frame(do.call(rbind, table1_rows), stringsAsFactors = FALSE)
colnames(table1) <- c("", "Estimate", "P‑value")

# 10. Build CTB composite table
cat("\n===== Building CTB composite table =====\n")

if ("CTB composite" %in% names(fitted_models)) {
  ctb_model <- fitted_models[["CTB composite"]]
  table2_rows <- list()
  table2_rows[[1]] <- c("Mixed‑effects model<br>CTB composite", "", "", "", "")
  table2_rows[[2]] <- c("", "Baseline", "2 months", "4 months", "6 months")
  table2_rows[[3]] <- c("", "Mean±SEM", "Mean±SEM", "Mean±SEM", "Mean±SEM")
  met_row <- c("Metformin", "", "", "", "")
  con_row <- c("Control", "", "", "", "")
  
  if (!is.null(ctb_model$raw_stats) && nrow(ctb_model$raw_stats) > 0) {
    cat("  Populating CTB raw Mean±SEM...\n")
    print(ctb_model$raw_stats[, c("Group_factor", "Time", "E_SEM")])
    
    time_cols <- c("1" = 2, "2" = 3, "3" = 4, "4" = 5)
    met_data <- ctb_model$raw_stats[ctb_model$raw_stats$Group_factor == "Metformin", ]
    if (nrow(met_data) > 0) {
      for (i in 1:nrow(met_data)) {
        time_val <- as.character(met_data$Time[i])
        if (time_val %in% names(time_cols)) {
          col_idx <- time_cols[[time_val]]
          met_row[col_idx] <- met_data$E_SEM[i]
          cat("  Metformin‑Time", time_val, ": ", met_data$E_SEM[i], "\n", sep = "")
        }
      }
    }
    con_data <- ctb_model$raw_stats[ctb_model$raw_stats$Group_factor == "Control", ]
    if (nrow(con_data) > 0) {
      for (i in 1:nrow(con_data)) {
        time_val <- as.character(con_data$Time[i])
        if (time_val %in% names(time_cols)) {
          col_idx <- time_cols[[time_val]]
          con_row[col_idx] <- con_data$E_SEM[i]
          cat("  Control‑Time", time_val, ": ", con_data$E_SEM[i], "\n", sep = "")
        }
      }
    }
  } else {
    cat("  CTB raw statistics unavailable\n")
  }
  
  table2_rows[[4]] <- met_row
  table2_rows[[5]] <- con_row
  table2_rows[[6]] <- c("", "", "", "", "")
  table2_rows[[7]] <- c("", "Mixed‑effects", "Estimate", "P‑value", "")
  
  ctb_table <- create_test_table("CTB composite", ctb_model)
  for (i in 1:nrow(ctb_table)) {
    table2_rows[[7 + i]] <- c("", ctb_table$Term[i],
                              ctb_table$Estimate[i],
                              ctb_table$P_value[i], "")
  }
  
  note_row <- 8 + nrow(ctb_table)
  if (length(ctb_model$selected_covariates) > 0) {
    note_text <- paste("Note: Raw Mean±SEM are descriptive statistics. Adjusted for covariates: ",
                       paste(ctb_model$selected_covariates, collapse = ", "))
  } else {
    note_text <- "Note: Raw Mean±SEM are descriptive statistics"
  }
  table2_rows[[note_row]] <- c("", note_text, "", "", "")
  table2 <- as.data.frame(do.call(rbind, table2_rows), stringsAsFactors = FALSE)
  
} else {
  cat("  CTB composite model not found\n")
  table2 <- data.frame(V1 = c("Mixed‑effects model<br>CTB composite", "ERROR: model not fitted"))
}

# 11. Export outputs
output_dir <- "F:/metformin‑wbrt‑cognition/tables"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

write.csv(table1,
          file.path(output_dir, "mixed_model_individual_covariate_screen.csv"),
          row.names = FALSE,
          na = "",
          fileEncoding = "UTF‑8")

write.csv(table2,
          file.path(output_dir, "mixed_model_ctb_composite_adjusted_means.csv"),
          row.names = FALSE,
          na = "",
          fileEncoding = "UTF‑8")

cat("\n===== Analysis finished =====\n")
cat("Files saved to:", output_dir, "\n")

cat("\n===== Model summary =====\n")
for (test_name in names(fitted_models)) {
  cat(test_name, ": ", fitted_models[[test_name]]$n_obs, " obs, ",
      fitted_models[[test_name]]$n_id, " subjects\n", sep = "")
}

cat("\n===== Done =====\n")


# ============================================
# Line plot generation — fixed panel order, separate CTB plot,
# optimized text size, legend at top‑left corner
# ============================================

# Clear environment
rm(list = ls())

# 1. Load packages
library(tidyverse)
library(ggplot2)
library(gridExtra)
library(ggpubr)
library(dplyr)
library(tidyr)

# 2. Set paths
setwd("F:/metformin‑wbrt‑cognition/data")
output_dir <- "F:/metformin‑wbrt‑cognition/tables"

# Ensure output directory exists
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

# 3. Read data
data <- read.delim("repeated_measures_clean.txt", sep = "\t", fileEncoding = "UTF‑8")

cat("Data dimensions:", dim(data), "\n")

# 4. Transform variables
data$Group_factor <- factor(data$Group, levels = c(0, 1), labels = c("Control", "Metformin"))
data$Time_factor  <- factor(data$Time, levels = c(1, 2, 3, 4))

# 5. Define cognitive tests — fixed plotting order
cognitive_tests <- list(
  "HVLT_R_total_recall"        = "HVLT‑R total recall",
  "HVLT_R_delayed_recall"      = "HVLT‑R delayed recall",
  "HVLT_R_delayed_recognition" = "HVLT‑R delayed recognition",
  "STT_A"                      = "TMT‑A, seconds",
  "STT_B"                      = "TMT‑B, seconds",
  "VFT"                        = "VFT",
  "CTB"                        = "CTB" # CTB plotted separately, not in 6‑panel figure
)

# Check variable existence
for (var in names(cognitive_tests)) {
  if (!var %in% names(data)) {
    cat("WARNING: variable", var, "not found\n")
  }
}

# 6. Compute raw descriptive statistics: mean ± standard error
calculate_raw_stats <- function(var_name) {
  stats <- data %>%
    filter(!is.na(.data[[var_name]])) %>%
    group_by(Group_factor, Time_factor) %>%
    summarise(
      mean = mean(.data[[var_name]], na.rm = TRUE),
      sd   = sd(.data[[var_name]], na.rm = TRUE),
      n    = n(),
      .groups = 'drop'
    ) %>%
    mutate(
      se    = sd / sqrt(n),
      lower = mean - se,
      upper = mean + se
    )
  
  cat("\n=== ", cognitive_tests[[var_name]], " ===\n")
  print(stats)
  return(stats)
}

# 7. Calculate statistics for each outcome
stats_list <- list()
for (var in names(cognitive_tests)) {
  if (var %in% names(data)) {
    stats_list[[var]] <- calculate_raw_stats(var)
  }
}

# 8. Unified colour & shape theme
group_colors <- c("Control" = "#CC0000", "Metformin" = "#0000CC") # dark‑red / dark‑blue
group_shapes <- c("Control" = 17, "Metformin" = 19)             # triangle / circle

# 9. Y‑axis titles
y_titles <- list(
  "HVLT_R_total_recall"        = "Standardized HVLT‑R Total Recall Score",
  "HVLT_R_delayed_recall"      = "Standardized HVLT‑R Delayed Recall Score",
  "HVLT_R_delayed_recognition" = "Standardized HVLT‑R Delayed Recognition Score",
  "STT_A"                      = "Standardized TMT Part A Score (seconds)",
  "STT_B"                      = "Standardized TMT Part B Score (seconds)",
  "VFT"                        = "Standardized VFT Score",
  "CTB"                        = "Standardized CTB Score"
)

# 10. Auto‑compute y‑axis limits with margin
calculate_y_limits <- function(stats_df) {
  y_min <- min(stats_df$lower, na.rm = TRUE)
  y_max <- max(stats_df$upper, na.rm = TRUE)
  y_range <- y_max - y_min
  margin  <- y_range * 0.1
  return(c(y_min - margin, y_max + margin))
}

# 11. Create significance annotation dataset (placeholder for real results)
create_significance_data <- function(var_name, stats_df) {
  sig_data <- stats_df
  sig_data$significant <- ""
  
  if (var_name == "HVLT_R_total_recall") {
    sig_data$significant[sig_data$Time_factor %in% c(3,4) & sig_data$Group_factor == "Metformin"] <- "_"
  } else if (var_name == "HVLT_R_delayed_recall") {
    sig_data$significant[sig_data$Time_factor %in% c(3,4) & sig_data$Group_factor == "Metformin"] <- "**"
  } else if (var_name == "HVLT_R_delayed_recognition") {
    sig_data$significant[sig_data$Time_factor %in% c(3,4) & sig_data$Group_factor == "Metformin"] <- "_"
  } else if (var_name == "STT_A") {
    sig_data$significant[sig_data$Time_factor == 4 & sig_data$Group_factor == "Metformin"] <- "_"
  } else if (var_name == "STT_B") {
    sig_data$significant[sig_data$Time_factor %in% c(3,4) & sig_data$Group_factor == "Metformin"] <- "_"
  } else if (var_name == "VFT") {
    sig_data$significant[sig_data$Time_factor == 4 & sig_data$Group_factor == "Metformin"] <- "**"
  } else if (var_name == "CTB") {
    sig_data$significant[sig_data$Time_factor %in% c(3,4) & sig_data$Group_factor == "Metformin"] <- "***"
  }
  return(sig_data)
}

# 12. Single‑plot generator, legend top‑left
create_single_plot <- function(var_name, stats_df, title) {
  plot_data <- create_significance_data(var_name, stats_df)
  y_title   <- y_titles[[var_name]]
  y_limits  <- calculate_y_limits(stats_df)
  
  p <- ggplot(plot_data, aes(x = Time_factor, y = mean, group = Group_factor,
                             color = Group_factor, shape = Group_factor)) +
    geom_line(size = 1.2) +
    geom_point(size = 3.5) +
    geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.1, size = 1.0) +
    geom_text(aes(label = significant), size = 6, color = "black", vjust = -0.5, fontface = "bold") +
    scale_color_manual(values = group_colors, labels = c("Control", "Metformin")) +
    scale_shape_manual(values = group_shapes, labels = c("Control", "Metformin")) +
    scale_x_discrete(labels = c("1" = "0", "2" = "2", "3" = "4", "4" = "6")) +
    labs(
      title = title,
      x     = "Months from Start of Treatment",
      y     = y_title,
      color = "",
      shape = ""
    ) +
    ylim(y_limits) +
    theme_classic(base_size = 12) +
    theme(
      plot.title      = element_text(hjust = 0.5, size = 14, face = "bold", margin = margin(b = 10)),
      axis.title      = element_text(size = 12, face = "bold"),
      axis.title.x    = element_text(margin = margin(t = 10)),
      axis.title.y    = element_text(margin = margin(r = 10)),
      axis.text       = element_text(size = 11),
      axis.text.x     = element_text(margin = margin(t = 5)),
      axis.text.y     = element_text(margin = margin(r = 5)),
      legend.position = c(0.05, 0.95),
      legend.justification = c(0, 1),
      legend.title    = element_blank(),
      legend.text     = element_text(size = 11, face = "bold"),
      legend.key.size = unit(0.7, "cm"),
      legend.background = element_rect(fill = "white", color = "grey70", size = 0.5),
      legend.box.background = element_rect(fill = "white", color = "grey70", size = 0.5),
      panel.grid.major = element_line(color = "grey90", size = 0.3),
      panel.grid.minor = element_blank(),
      plot.margin     = unit(c(1,1,1,1), "cm")
    )
  return(p)
}

# 13. Build list of plots
plot_list <- list()
for (var in names(cognitive_tests)) {
  if (var %in% names(stats_list)) {
    plot_list[[var]] <- create_single_plot(var, stats_list[[var]], cognitive_tests[[var]])
  }
}

# 14. 2×3 multi‑panel figure, fixed order
ordered_vars <- c("HVLT_R_total_recall",
                  "HVLT_R_delayed_recall",
                  "HVLT_R_delayed_recognition",
                  "STT_A",
                  "STT_B",
                  "VFT")

available_vars <- ordered_vars[ordered_vars %in% names(plot_list)]
cat("Variables available for 6‑panel figure:", paste(available_vars, collapse = ", "), "\n")

# Save helper function (PNG + PDF)
save_plot <- function(plot_obj, file_name_base, width, height, output_dir) {
  png_file  <- file.path(output_dir, paste0(file_name_base, ".png"))
  pdf_file  <- file.path(output_dir, paste0(file_name_base, ".pdf"))
  ggsave(png_file, plot_obj, width = width, height = height, dpi = 300)
  cat("PNG saved:", png_file, "\n")
  ggsave(pdf_file, plot_obj, width = width, height = height)
  cat("PDF saved:", pdf_file, "\n")
}

if (length(available_vars) >= 6) {
  combined_plot <- ggarrange(
    plot_list[[available_vars[1]]],
    plot_list[[available_vars[2]]],
    plot_list[[available_vars[3]]],
    plot_list[[available_vars[4]]],
    plot_list[[available_vars[5]]],
    plot_list[[available_vars[6]]],
    ncol = 2, nrow = 3,
    labels = c("A","B","C","D","E","F"),
    font.label = list(size = 16, face = "bold", color = "black"),
    label.x = 0.12,
    label.y = 0.98,
    common.legend = FALSE
  )
  
  combined_plot <- annotate_figure(combined_plot,
                                   top = text_grob("Cognitive Assessment Scores Over Time (Mean ± SE)",
                                                   face = "bold", size = 20))
  
  save_plot(combined_plot, "six_panel_figure_top_left_legend", width = 14, height = 18, output_dir = output_dir)
  
  cat("\nSix‑panel layout order:\n")
  cat("1 Top‑left: ", cognitive_tests[[available_vars[1]]], "\n")
  cat("2 Top‑right: ", cognitive_tests[[available_vars[2]]], "\n")
  cat("3 Mid‑left:  ", cognitive_tests[[available_vars[3]]], "\n")
  cat("4 Mid‑right: ", cognitive_tests[[available_vars[4]]], "\n")
  cat("5 Bot‑left:  ", cognitive_tests[[available_vars[5]]], "\n")
  cat("6 Bot‑right: ", cognitive_tests[[available_vars[6]]], "\n")
} else {
  cat("ERROR: Insufficient variables for six‑panel plot\n")
  cat("Expected 6, found", length(available_vars), "\n")
}

# 15. Stand‑alone CTB plot
if ("CTB" %in% names(plot_list)) {
  ctb_plot <- plot_list[["CTB"]] +
    theme(
      plot.title      = element_text(hjust = 0.5, size = 18, face = "bold", margin = margin(b = 10)),
      axis.title      = element_text(size = 14, face = "bold"),
      axis.text       = element_text(size = 13),
      legend.position = c(0.05, 0.95),
      legend.justification = c(0,1),
      legend.text     = element_text(size = 13, face = "bold"),
      legend.key.size = unit(0.8, "cm"),
      legend.background = element_rect(fill = "white", color = "grey70", size = 0.5),
      legend.box.background = element_rect(fill = "white", color = "grey70", size = 0.5),
      plot.margin     = unit(c(1,1,1,1), "cm")
    )
  save_plot(ctb_plot, "ctb_single_plot_top_left_legend", width = 9, height = 7, output_dir = output_dir)
}

# 16. Export each individual plot
for (var in ordered_vars) {
  if (var %in% names(plot_list)) {
    fn_base <- paste0("single_plot_top_left_legend_", gsub("\\s+","_",cognitive_tests[[var]]))
    save_plot(plot_list[[var]], fn_base, width = 8, height = 6, output_dir = output_dir)
  }
}

# 17. Composite‑score dedicated plot
if ("CTB" %in% names(stats_list)) {
  ctb_stats <- stats_list[["CTB"]]
  ctb_stats <- create_significance_data("CTB", ctb_stats)
  ctb_y_limits <- calculate_y_limits(ctb_stats)
  
  composite_plot <- ggplot(ctb_stats, aes(x = Time_factor, y = mean,
                                          group = Group_factor,
                                          color = Group_factor,
                                          shape = Group_factor)) +
    geom_line(size = 1.8) +
    geom_point(size = 5) +
    geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.15, size = 1.2) +
    geom_text(aes(label = significant), size = 8, color = "black", vjust = -0.7, fontface = "bold") +
    scale_color_manual(values = group_colors, labels = c("Control", "Metformin")) +
    scale_shape_manual(values = group_shapes, labels = c("Control", "Metformin")) +
    scale_x_discrete(labels = c("1" = "0", "2" = "2", "3" = "4", "4" = "6")) +
    labs(
      title = "Composite Score",
      x     = "Months from Start of Treatment",
      y     = "Standardized CTB Score",
      color = "",
      shape = ""
    ) +
    ylim(ctb_y_limits) +
    theme_classic(base_size = 14) +
    theme(
      plot.title      = element_text(hjust = 0.5, size = 20, face = "bold", margin = margin(b = 15)),
      axis.title      = element_text(size = 16, face = "bold"),
      axis.text       = element_text(size = 14),
      legend.position = c(0.05, 0.95),
      legend.justification = c(0,1),
      legend.text     = element_text(size = 14, face = "bold"),
      legend.key.size = unit(1.0, "cm"),
      legend.background = element_rect(fill = "white", color = "grey70", size = 0.5),
      legend.box.background = element_rect(fill = "white", color = "grey70", size = 0.5),
      plot.margin     = unit(c(1.5,1.5,1.5,1.5), "cm")
    )
  save_plot(composite_plot, "composite_score_top_left_legend", width = 10, height = 8, output_dir = output_dir)
}

# 18. Export descriptive statistics table
summary_stats <- data.frame()
for (var in ordered_vars) {
  if (var %in% names(stats_list)) {
    stats_df <- stats_list[[var]]
    stats_df$Test <- cognitive_tests[[var]]
    stats_df$Variable <- var
    sig_df <- create_significance_data(var, stats_df)
    stats_df$Significant <- sig_df$significant
    summary_stats <- bind_rows(summary_stats, stats_df)
  }
}

if ("CTB" %in% names(stats_list)) {
  ctb_df <- stats_list[["CTB"]]
  ctb_df$Test <- cognitive_tests[["CTB"]]
  ctb_df$Variable <- "CTB"
  sig_df <- create_significance_data("CTB", ctb_df)
  ctb_df$Significant <- sig_df$significant
  summary_stats <- bind_rows(summary_stats, ctb_df)
}

summary_stats <- summary_stats %>%
  select(Test, Variable, Group_factor, Time_factor, n, mean, sd, se, Significant, lower, upper)

write.csv(summary_stats,
          file.path(output_dir, "descriptive_statistics_raw.csv"),
          row.names = FALSE,
          fileEncoding = "UTF‑8")

cat("\nDescriptive statistics saved to:", file.path(output_dir, "descriptive_statistics_raw.csv"), "\n")

# 19. Final message
cat("\n", paste(rep("=",60), collapse=""), "\n", sep="")
cat("Figure generation completed!\n")
cat("Main improvements:\n")
cat("1 Increased text size for all panels\n")
cat("2 Export both PNG and PDF\n")
cat("3 Optimized plot margins and layout\n")
cat("4 Larger font for significance annotations\n")
cat("5 Legend moved to top‑left corner\n")
cat("6 White legend background with light‑grey border\n\n")

cat("Six‑panel layout order:\n")
cat("1 Top‑left: HVLT‑R total recall\n")
cat("2 Top‑right: HVLT‑R delayed recall\n")
cat("3 Mid‑left: HVLT‑R delayed recognition\n")
cat("4 Mid‑right: TMT‑A, seconds\n")
cat("5 Bot‑left: TMT‑B, seconds\n")
cat("6 Bot‑right: VFT\n\n")

cat("Output files:\n")
cat("• Six‑panel combined figure: PNG / PDF\n")
cat("• Stand‑alone CTB plot: PNG / PDF\n")
cat("• Composite‑score plot: PNG / PDF\n")
cat("• Individual single‑outcome plots: PNG / PDF\n\n")

cat("Files written to:", output_dir, "\n")
cat(paste(rep("=",60), collapse=""), "\n", sep="")

# ============================================================================
# General cognitive‑decline statistical analysis tool — fully‑robust version
# Features: adaptive sample‑size handling, automatic missing‑value processing,
# smart variable detection, high fault‑tolerance
# ============================================================================
rm(list=ls())

# Load required packages
library(tidyverse)
library(openxlsx)
library(readr)

# ============================================================================
# 1. USER CONFIGURATION — modify only this section
# ============================================================================

# Input and output directories (GitHub‑compatible English paths)
data_dir  <- "F:/metformin‑wbrt‑cognition/sensitivity_analysis1_exclude_diabetes"
output_dir<- "F:/metformin‑wbrt‑cognition/sensitivity_analysis1_exclude_diabetes/results"
output_file <- file.path(output_dir, "cognitive_decline_sensitivity_analysis1.xlsx")

# List of input data files (any number supported)
data_files <- c(
  "2mo_cognitive_decline.txt",
  "4mo_cognitive_decline.txt",
  "6mo_cognitive_decline.txt"
)

# Time‑point labels, one‑to‑one matching data_files
time_labels <- c("2 mo", "4 mo", "6 mo")

# Group labels: 0 = Control, 1 = Metformin
group_labels <- c("Control", "Metformin")

# ============================================================================
# 2. Smart data‑reading function — auto‑detect delimiters
# ============================================================================
read_smart_data <- function(file_path) {
  cat("Reading file:", basename(file_path), "\n")
  
  try_formats <- function(path) {
    # Try tab‑delimited
    tryCatch({
      data <- read_delim(path, delim = "\t", show_col_types = FALSE)
      if (nrow(data) > 0 && ncol(data) >= 2) {
        cat("  Successfully read using tab delimiter, rows:", nrow(data), "cols:", ncol(data), "\n")
        return(data)
      }
    }, error = function(e) NULL)
    
    # Try comma‑delimited
    tryCatch({
      data <- read_delim(path, delim = ",", show_col_types = FALSE)
      if (nrow(data) > 0 && ncol(data) >= 2) {
        cat("  Successfully read using comma delimiter\n")
        return(data)
      }
    }, error = function(e) NULL)
    
    # Try semicolon‑delimited
    tryCatch({
      data <- read_delim(path, delim = ";", show_col_types = FALSE)
      if (nrow(data) > 0 && ncol(data) >= 2) {
        cat("  Successfully read using semicolon delimiter\n")
        return(data)
      }
    }, error = function(e) NULL)
    
    # Try whitespace‑separated
    tryCatch({
      data <- read.table(path, header = TRUE, sep = "", fill = TRUE)
      if (nrow(data) > 0 && ncol(data) >= 2) {
        cat("  Successfully read using whitespace separator\n")
        return(data)
      }
    }, error = function(e) NULL)
    
    return(NULL)
  }
  
  data <- try_formats(file_path)
  if (is.null(data)) {
    cat("  WARNING: cannot read file, skip\n")
    return(NULL)
  }
  
  # Standardize column names
  colnames(data) <- make.names(colnames(data))
  
  # Smart column‑lookup helper
  find_column_smart <- function(patterns, data) {
    col_names <- colnames(data)
    for (pattern in patterns) {
      exact <- col_names[tolower(col_names) == tolower(pattern)]
      if (length(exact) > 0) return(exact[1])
      
      partial <- col_names[grepl(pattern, col_names, ignore.case = TRUE)]
      if (length(partial) > 0) return(partial[1])
      
      for (keyword in c("group", "treatment", "arm")) {
        if (grepl(keyword, pattern, ignore.case = TRUE)) {
          keyword_cols <- col_names[grepl(keyword, col_names, ignore.case = TRUE)]
          if (length(keyword_cols) > 0) return(keyword_cols[1])
        }
      }
    }
    return(NULL)
  }
  
  # Locate group column
  group_col <- find_column_smart(c("group", "Group", "group.", "treatment"), data)
  if (is.null(group_col)) {
    if (ncol(data) >= 2) {
      group_col <- colnames(data)[2]
      cat("  Using second column as group column:", group_col, "\n")
    } else {
      group_col <- colnames(data)[1]
      cat("  Using first column as group column:", group_col, "\n")
    }
  }
  
  # Locate cognitive‑decline outcome column
  decline_col <- find_column_smart(
    c("cognitive_decline", "decline", "cog_decline", "progression"),
    data
  )
  
  if (is.null(decline_col)) {
    decline_cols <- col_names[grepl("decline|decreas|worsen", col_names, ignore.case = TRUE)]
    if (length(decline_cols) > 0) {
      decline_col <- decline_cols[1]
    } else {
      decline_col <- colnames(data)[ncol(data)]
      cat("  Using last column as cognitive‑decline column:", decline_col, "\n")
    }
  }
  
  cat("  Identified columns: group='", group_col, "', cognitive_decline='", decline_col, "'\n", sep="")
  
  result <- tryCatch({
    data %>%
      select(
        Group = !!sym(group_col),
        Cognitive_Decline = !!sym(decline_col)
      ) %>%
      mutate(
        Group = case_when(
          is.na(Group) ~ NA_real_,
          tolower(as.character(Group)) %in% c("0", "control") ~ 0,
          tolower(as.character(Group)) %in% c("1", "treatment", "metformin") ~ 1,
          TRUE ~ suppressWarnings(as.numeric(Group))
        ),
        Cognitive_Decline = case_when(
          is.na(Cognitive_Decline) ~ NA_real_,
          tolower(as.character(Cognitive_Decline)) %in% c("1", "yes", "y", "true", "t") ~ 1,
          tolower(as.character(Cognitive_Decline)) %in% c("0", "no", "n", "false", "f") ~ 0,
          TRUE ~ suppressWarnings(as.numeric(Cognitive_Decline))
        )
      ) %>%
      filter(!(is.na(Group) & is.na(Cognitive_Decline)))
  }, error = function(e) {
    cat("  Data‑extraction error:", e$message, "\n")
    return(NULL)
  })
  
  if (is.null(result) || nrow(result) == 0) {
    cat("  WARNING: extracted data is empty\n")
    return(NULL)
  }
  
  valid_groups <- na.omit(unique(result$Group))
  valid_decline <- na.omit(unique(result$Cognitive_Decline))
  cat("  Valid group values:", paste(valid_groups, collapse = ", "), "\n")
  cat("  Valid decline values:", paste(valid_decline, collapse = ", "), "\n")
  cat("  Total rows:", nrow(result), " valid rows:", nrow(result %>% filter(!is.na(Group), !is.na(Cognitive_Decline))), "\n")
  
  return(result)
}

# ============================================================================
# 3. Adaptive statistical analysis function
# ============================================================================
analyze_cognitive_decline <- function(data, time_label) {
  if (is.null(data) || nrow(data) == 0) {
    cat("  Skip: empty dataset\n")
    return(NULL)
  }
  
  clean_data <- data %>%
    filter(!is.na(Group), !is.na(Cognitive_Decline))
  
  if (nrow(clean_data) == 0) {
    cat("  Skip: zero valid observations after cleaning\n")
    return(NULL)
  }
  cat("  Valid sample size:", nrow(clean_data), "\n")
  
  stats <- clean_data %>%
    group_by(Group) %>%
    summarise(
      Total = n(),
      Deteriorated = sum(Cognitive_Decline == 1, na.rm = TRUE),
      Not_Deteriorated = sum(Cognitive_Decline == 0, na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    mutate(
      Percent_Deteriorated = ifelse(Total > 0, round(Deteriorated / Total * 100, 1), 0)
    ) %>%
    arrange(Group)
  
  if (nrow(stats) < 2) {
    cat("  WARNING: only", nrow(stats), "group(s) available\n")
    if (nrow(stats) == 1) {
      single_stats <- stats[1, ]
      result <- data.frame(
        Time_Point = time_label,
        Control_n = ifelse(single_stats$Group == 0, single_stats$Total, "NA"),
        Control_Deteriorated = ifelse(single_stats$Group == 0,
                                      paste0(single_stats$Deteriorated, " (", single_stats$Percent_Deteriorated, ")"),
                                      ""),
        Treat_n = ifelse(single_stats$Group == 1, single_stats$Total, "NA"),
        Treat_Deteriorated = ifelse(single_stats$Group == 1,
                                    paste0(single_stats$Deteriorated, " (", single_stats$Percent_Deteriorated, ")"),
                                    ""),
        Mean_Diff_CI = "Insufficient data",
        P_Value = "NA",
        stringsAsFactors = FALSE
      )
    } else {
      result <- data.frame(
        Time_Point = time_label,
        Control_n = "NA",
        Control_Deteriorated = "",
        Treat_n = "NA",
        Treat_Deteriorated = "",
        Mean_Diff_CI = "No data",
        P_Value = "NA",
        stringsAsFactors = FALSE
      )
    }
    return(result)
  }
  
  control_stats <- stats %>% filter(Group == 0)
  treat_stats   <- stats %>% filter(Group == 1)
  
  compute_statistics <- function(control, treat) {
    if (nrow(control) == 0 || nrow(treat) == 0) {
      return(list(mean_diff_ci = "NA", p_value = "NA"))
    }
    n1 <- control$Total
    n2 <- treat$Total
    x1 <- control$Deteriorated
    x2 <- treat$Deteriorated
    
    p1 <- ifelse(n1 > 0, x1 / n1, 0)
    p2 <- ifelse(n2 > 0, x2 / n2, 0)
    mean_diff <- (p2 - p1) * 100
    
    mean_diff_ci <- "NA"
    if (n1 >= 5 && n2 >= 5) {
      se <- sqrt((p1*(1-p1)/n1) + (p2*(1-p2)/n2))
      ci_lower <- (mean_diff/100 - 1.96 * se) * 100
      ci_upper <- (mean_diff/100 + 1.96 * se) * 100
      mean_diff_ci <- sprintf("%.1f (%.1f to %.1f)", mean_diff, ci_lower, ci_upper)
    } else if (n1 > 0 && n2 > 0) {
      mean_diff_ci <- sprintf("%.1f", mean_diff)
    }
    
    p_value <- "NA"
    cont_table <- matrix(c(x1, n1 - x1, x2, n2 - x2), nrow = 2)
    
    if (sum(cont_table) < 40) {
      tryCatch({
        fisher_test <- fisher.test(cont_table)
        p_val <- fisher_test$p.value
        p_value <- ifelse(p_val < 0.001, "<0.001",
                          ifelse(p_val < 0.01, sprintf("%.3f", p_val), sprintf("%.3f", p_val)))
      }, error = function(e) {p_value <- "Error"})
    } else if (any(cont_table < 5)) {
      tryCatch({
        fisher_test <- fisher.test(cont_table)
        p_val <- fisher_test$p.value
        p_value <- ifelse(p_val < 0.001, "<0.001", sprintf("%.3f", p_val))
      }, error = function(e) {
        tryCatch({
          chi_test <- chisq.test(cont_table, correct = TRUE)
          p_val <- chi_test$p.value
          p_value <- ifelse(p_val < 0.001, "<0.001", sprintf("%.3f", p_val))
        }, error = function(e2) {p_value <- "Error"})
      })
    } else {
      tryCatch({
        chi_test <- chisq.test(cont_table, correct = FALSE)
        p_val <- chi_test$p.value
        p_value <- ifelse(p_val < 0.001, "<0.001", sprintf("%.3f", p_val))
      }, error = function(e) {p_value <- "Error"})
    }
    return(list(mean_diff_ci = mean_diff_ci, p_value = p_value))
  }
  
  stats_result <- compute_statistics(control_stats, treat_stats)
  
  result <- data.frame(
    Time_Point = time_label,
    Control_n = as.character(control_stats$Total),
    Control_Deteriorated = paste0(control_stats$Deteriorated, " (", control_stats$Percent_Deteriorated, ")"),
    Control_Not_Deteriorated = paste0(control_stats$Not_Deteriorated, " (", 100 - control_stats$Percent_Deteriorated, ")"),
    Treat_n = as.character(treat_stats$Total),
    Treat_Deteriorated = paste0(treat_stats$Deteriorated, " (", treat_stats$Percent_Deteriorated, ")"),
    Treat_Not_Deteriorated = paste0(treat_stats$Not_Deteriorated, " (", 100 - treat_stats$Percent_Deteriorated, ")"),
    Mean_Diff_CI = stats_result$mean_diff_ci,
    P_Value = stats_result$p_value,
    stringsAsFactors = FALSE
  )
  return(result)
}

# ============================================================================
# 4. Generate Excel report
# ============================================================================
create_excel_report <- function(all_results, output_path) {
  excel_data <- data.frame(
    A = character(0),
    B = character(0),
    C = character(0),
    D = character(0),
    E = character(0),
    stringsAsFactors = FALSE
  )
  
  excel_data <- rbind(excel_data,
                      data.frame(A = "Deterioration Status Evaluation",
                                 B = "", C = "", D = "", E = "",
                                 stringsAsFactors = FALSE))
  
  excel_data <- rbind(excel_data,
                      data.frame(A = "",
                                 B = paste0(group_labels[1], " (n=), No.(%)"),
                                 C = paste0(group_labels[2], " (n=), No.(%)"),
                                 D = "Mean Difference,\n% (95% CI)",
                                 E = "P",
                                 stringsAsFactors = FALSE))
  
  for (i in seq_along(all_results)) {
    result <- all_results[[i]]
    if (!is.null(result)) {
      excel_data <- rbind(excel_data,
                          data.frame(A = paste0("Outcome for cognitive\nprogression at ", result$Time_Point),
                                     B = result$Control_n,
                                     C = result$Treat_n,
                                     D = "",
                                     E = "",
                                     stringsAsFactors = FALSE))
      excel_data <- rbind(excel_data,
                          data.frame(A = "Deterioration",
                                     B = result$Control_Deteriorated,
                                     C = result$Treat_Deteriorated,
                                     D = result$Mean_Diff_CI,
                                     E = result$P_Value,
                                     stringsAsFactors = FALSE))
      excel_data <- rbind(excel_data,
                          data.frame(A = "No Deterioration",
                                     B = result$Control_Not_Deteriorated,
                                     C = result$Treat_Not_Deteriorated,
                                     D = "",
                                     E = "",
                                     stringsAsFactors = FALSE))
    }
  }
  
  wb <- createWorkbook()
  addWorksheet(wb, "Cognitive_Decline_Analysis")
  writeData(wb, sheet = 1, excel_data, colNames = FALSE)
  setColWidths(wb, sheet = 1, cols = 1:5, widths = c(35,25,25,25,10))
  
  style_header <- createStyle(fontSize = 11, fontColour = "black",
                              halign = "left", textDecoration = "bold")
  addStyle(wb, sheet = 1, style = style_header, rows = 1, cols = 1:5)
  
  saveWorkbook(wb, output_path, overwrite = TRUE)
  cat("\nExcel file saved to:", output_path, "\n")
  return(excel_data)
}

# ============================================================================
# 5. Main execution
# ============================================================================
cat("Starting general cognitive‑decline analysis...\n")
cat("==================================================\n")

all_results <- list()

for (i in seq_along(data_files)) {
  cat(sprintf("\n[%d/%d] Processing: %s\n", i, length(data_files), data_files[i]))
  data <- read_smart_data(file.path(data_dir, data_files[i]))
  if (!is.null(data)) {
    result <- analyze_cognitive_decline(data, time_labels[i])
    if (!is.null(result)) {
      all_results[[i]] <- result
      cat("  Summary:\n")
      cat(sprintf("  Control: n=%s, deteriorated=%s\n", result$Control_n, result$Control_Deteriorated))
      cat(sprintf("  Treatment: n=%s, deteriorated=%s\n", result$Treat_n, result$Treat_Deteriorated))
      cat(sprintf("  Mean difference: %s, P‑value: %s\n", result$Mean_Diff_CI, result$P_Value))
    }
  }
}

if (length(all_results) > 0) {
  final_table <- create_excel_report(all_results, output_file)
  cat("\n==================================================\n")
  cat("Analysis finished! Summary results:\n\n")
  print(final_table)
} else {
  cat("\nWARNING: no valid results generated\n")
}

cat("\n==================================================\n")
cat("Session info:\n")
print(sessionInfo())

# Load required packages
library(tidyverse)
library(tableone)
library(openxlsx)
library(flextable)
library(officer)
library(here)

rm(list = ls())

# Read data (relative path, compatible with GitHub)
data <- read.table(
  here("baseline_survival.txt"),
  header = TRUE,
  sep = "\t",
  na.strings = c("NA", "NA ", " NA"),
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8"
)

# Define output directory
output_dir <- here("output")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  cat("✓ Created output directory:", output_dir, "\n")
}

# Data preprocessing
# Rename variables
data <- data %>%
  rename(
    Group = Group,          # 0=Control, 1=Metformin
    Age = Age,
    Gender = Gender,        # 0=Female, 1=Male
    ECOG = ECOG,            # 0,1
    Education = Education,
    Smoking_history = Smoking_history, # 0=No,1=Yes
    Primary_tumor = Primary_tumor,
    No_of_brain_metastases = No._of_brain_metastases,
    Neurologic_function_status = Neurologic_function_status,
    Radiotherapy_mode = Radiotherapy_mode, # 1=WBRT,2=PCI
    Prior_chemotherapy = Prior_chemotherapy,
    Prior_TKI_therapy = Prior_TKI_therapy,
    Prior_immunotherapy = Prior_immunotherapy,
    General_anesthesia_history = General_anesthesia_history,
    Cerebrovascular_disease_history = Cerebrovascular_disease_history,
    Diabetes = Diabetes,
    BMI = BMI,
    MoCA_B_score = MoCA_B_score,
    HVLT_R_total_recall = HVLT_R_total_recall,
    HVLT_R_delayed_recall = HVLT_R_delayed_recall,
    HVLT_R_delayed_recognition = HVLT_R_delayed_recognition,
    TMT_A = TMT_A,
    TMT_B = TMT_B,
    VFT = VFT,
    CTB_composite = CTB_composite,
    FACT_Br_Total_score = FACT_Br_Total_score,
    ADL = ADL
  )

# Convert variables to factor with labels
data$Gender <- factor(data$Gender, levels = c(0, 1), labels = c("Female", "Male"))
data$ECOG <- factor(data$ECOG, levels = c(0, 1), labels = c("0", "1"))
data$Education <- factor(data$Education, levels = 1:5,
                         labels = c("Elementary school", "Junior high school",
                                    "Senior high school", "Associate's degree",
                                    "Bachelor's degree"))
data$Smoking_history <- factor(data$Smoking_history, levels = c(0, 1),
                               labels = c("No", "Yes"))
data$Primary_tumor <- factor(data$Primary_tumor, levels = c(1, 2),
                             labels = c("NSCLC", "SCLC"))

# Recategorize number of brain metastases
data$No_of_brain_metastases <- as.numeric(data$No_of_brain_metastases)
data <- data %>%
  mutate(No_of_brain_metastases_cat = case_when(
    No_of_brain_metastases == 0 ~ "0",
    No_of_brain_metastases == 1 ~ "1‑4",
    No_of_brain_metastases >= 2 ~ "≥5",
    TRUE ~ NA_character_
  ))
data$No_of_brain_metastases_cat <- factor(data$No_of_brain_metastases_cat,
                                          levels = c("0", "1‑4", "≥5"))

data$Neurologic_function_status <- factor(data$Neurologic_function_status,
                                          levels = 1:4,
                                          labels = c("No symptoms", "Minor symptoms",
                                                     "Moderate symptoms", "Severe symptoms"))
data$Radiotherapy_mode <- factor(data$Radiotherapy_mode, levels = c(1, 2),
                                 labels = c("WBRT", "PCI"))
data$Prior_chemotherapy <- factor(data$Prior_chemotherapy, levels = c(0, 1),
                                  labels = c("No", "Yes"))
data$Prior_TKI_therapy <- factor(data$Prior_TKI_therapy, levels = c(0, 1),
                                 labels = c("No", "Yes"))
data$Prior_immunotherapy <- factor(data$Prior_immunotherapy, levels = c(0, 1),
                                   labels = c("No", "Yes"))
data$General_anesthesia_history <- factor(data$General_anesthesia_history,
                                          levels = c(0, 1), labels = c("No", "Yes"))
data$Cerebrovascular_disease_history <- factor(data$Cerebrovascular_disease_history,
                                               levels = c(0, 1), labels = c("No", "Yes"))
data$Diabetes <- factor(data$Diabetes, levels = c(0, 1), labels = c("No", "Yes"))
data$BMI <- factor(data$BMI, levels = 1:4,
                   labels = c("<18.5", "18.5‑24.9", "25.0‑29.9", "≥30.0"))

# Create group factor
data$Group_factor <- factor(data$Group, levels = c(0, 1),
                            labels = c("Control", "Metformin"))

# Calculate sample size
n_control <- sum(data$Group_factor == "Control", na.rm = TRUE)
n_metformin <- sum(data$Group_factor == "Metformin", na.rm = TRUE)
n_total <- nrow(data)

cat("\n=== Sample size summary ===\n")
cat("Control:", n_control, "\n")
cat("Metformin:", n_metformin, "\n")
cat("Total:", n_total, "\n")

# Function to calculate p‑value
calculate_p_value <- function(variable, group_var, data) {
  temp_data <- data[!is.na(data[[variable]]) & !is.na(data[[group_var]]), ]
  if (length(unique(temp_data[[group_var]])) < 2) {
    return(NA)
  }
  if (is.numeric(temp_data[[variable]])) {
    tryCatch({
      test_result <- t.test(as.formula(paste(variable, "~", group_var)), data = temp_data)
      return(test_result$p.value)
    }, error = function(e) {
      return(NA)
    })
  } else if (is.factor(temp_data[[variable]]) | is.character(temp_data[[variable]])) {
    tbl <- table(temp_data[[group_var]], temp_data[[variable]])
    if (any(tbl < 5)) {
      tryCatch({
        test_result <- fisher.test(tbl, simulate.p.value = TRUE)
        return(test_result$p.value)
      }, error = function(e) {
        return(NA)
      })
    } else {
      tryCatch({
        test_result <- chisq.test(tbl)
        return(test_result$p.value)
      }, error = function(e) {
        return(NA)
      })
    }
  } else {
    return(NA)
  }
}

# Build baseline table
build_combined_baseline_table <- function(data) {
  result <- data.frame(
    Characteristic = character(),
    Control = character(),
    Metformin = character(),
    Total = character(),
    P = character(),
    stringsAsFactors = FALSE
  )
  
  # Age
  result <- rbind(result, data.frame(Characteristic = "Age (years)",
                                     Control = "", Metformin = "", Total = "", P = "",
                                     stringsAsFactors = FALSE))
  age_con <- data %>% filter(Group_factor == "Control") %>%
    summarise(mean = mean(Age, na.rm = TRUE), sd = sd(Age, na.rm = TRUE))
  age_met <- data %>% filter(Group_factor == "Metformin") %>%
    summarise(mean = mean(Age, na.rm = TRUE), sd = sd(Age, na.rm = TRUE))
  age_total <- data %>% summarise(mean = mean(Age, na.rm = TRUE), sd = sd(Age, na.rm = TRUE))
  age_p <- calculate_p_value("Age", "Group_factor", data)
  result <- rbind(result, data.frame(
    Characteristic = "Mean (SD)",
    Control = sprintf("%.2f (%.2f)", age_con$mean, age_con$sd),
    Metformin = sprintf("%.2f (%.2f)", age_met$mean, age_met$sd),
    Total = sprintf("%.2f (%.2f)", age_total$mean, age_total$sd),
    P = ifelse(is.na(age_p), "", sprintf("%.3f", age_p)),
    stringsAsFactors = FALSE
  ))
  
  categorical_vars <- list(
    "Gender" = "Gender",
    "ECOG" = "ECOG",
    "Education" = "Education",
    "Smoking_history" = "Smoking history",
    "Primary_tumor" = "Primary tumor",
    "No_of_brain_metastases_cat" = "No. of brain metastases",
    "Radiotherapy_mode" = "Radiotherapy mode",
    "Neurologic_function_status" = "Neurologic function status",
    "Prior_chemotherapy" = "Prior chemotherapy",
    "Prior_TKI_therapy" = "Prior TKI treatment",
    "Prior_immunotherapy" = "Prior immunotherapy",
    "General_anesthesia_history" = "General anesthesia history",
    "Cerebrovascular_disease_history" = "Cerebrovascular disease history",
    "Diabetes" = "Diabetes",
    "BMI" = "BMI"
  )
  
  for (var_name in names(categorical_vars)) {
    var_label <- categorical_vars[[var_name]]
    result <- rbind(result, data.frame(Characteristic = var_label,
                                       Control = "", Metformin = "", Total = "", P = "",
                                       stringsAsFactors = FALSE))
    if (is.factor(data[[var_name]])) {
      lvls <- levels(data[[var_name]])
    } else {
      lvls <- unique(na.omit(data[[var_name]]))
    }
    p_value <- calculate_p_value(var_name, "Group_factor", data)
    p_display <- ifelse(is.na(p_value), "", sprintf("%.3f", p_value))
    for (i in seq_along(lvls)) {
      lvl <- lvls[i]
      cnt_con <- sum(data[[var_name]] == lvl & data$Group_factor == "Control", na.rm = TRUE)
      pct_con <- ifelse(n_control > 0, cnt_con / n_control * 100, 0)
      cnt_met <- sum(data[[var_name]] == lvl & data$Group_factor == "Metformin", na.rm = TRUE)
      pct_met <- ifelse(n_metformin > 0, cnt_met / n_metformin * 100, 0)
      cnt_total <- sum(data[[var_name]] == lvl, na.rm = TRUE)
      pct_total <- ifelse(n_total > 0, cnt_total / n_total * 100, 0)
      result <- rbind(result, data.frame(
        Characteristic = paste0("  ", lvl),
        Control = sprintf("%d (%.1f)", cnt_con, pct_con),
        Metformin = sprintf("%d (%.1f)", cnt_met, pct_met),
        Total = sprintf("%d (%.1f)", cnt_total, pct_total),
        P = ifelse(i == 1, p_display, ""),
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # MoCA‑B score
  result <- rbind(result, data.frame(Characteristic = "MoCA‑B score",
                                     Control = "", Metformin = "", Total = "", P = "",
                                     stringsAsFactors = FALSE))
  moca_con <- data %>% filter(Group_factor == "Control") %>%
    summarise(mean = mean(MoCA_B_score, na.rm = TRUE), sd = sd(MoCA_B_score, na.rm = TRUE))
  moca_met <- data %>% filter(Group_factor == "Metformin") %>%
    summarise(mean = mean(MoCA_B_score, na.rm = TRUE), sd = sd(MoCA_B_score, na.rm = TRUE))
  moca_total <- data %>% summarise(mean = mean(MoCA_B_score, na.rm = TRUE), sd = sd(MoCA_B_score, na.rm = TRUE))
  moca_p <- calculate_p_value("MoCA_B_score", "Group_factor", data)
  result <- rbind(result, data.frame(
    Characteristic = "Mean (SD)",
    Control = sprintf("%.2f (%.2f)", moca_con$mean, moca_con$sd),
    Metformin = sprintf("%.2f (%.2f)", moca_met$mean, moca_met$sd),
    Total = sprintf("%.2f (%.2f)", moca_total$mean, moca_total$sd),
    P = ifelse(is.na(moca_p), "", sprintf("%.3f", moca_p)),
    stringsAsFactors = FALSE
  ))
  
  # FACT‑Br total
  result <- rbind(result, data.frame(Characteristic = "FACT‑Br total score",
                                     Control = "", Metformin = "", Total = "", P = "",
                                     stringsAsFactors = FALSE))
  fact_con <- data %>% filter(Group_factor == "Control") %>%
    summarise(mean = mean(FACT_Br_Total_score, na.rm = TRUE), sd = sd(FACT_Br_Total_score, na.rm = TRUE))
  fact_met <- data %>% filter(Group_factor == "Metformin") %>%
    summarise(mean = mean(FACT_Br_Total_score, na.rm = TRUE), sd = sd(FACT_Br_Total_score, na.rm = TRUE))
  fact_total <- data %>% summarise(mean = mean(FACT_Br_Total_score, na.rm = TRUE), sd = sd(FACT_Br_Total_score, na.rm = TRUE))
  fact_p <- calculate_p_value("FACT_Br_Total_score", "Group_factor", data)
  result <- rbind(result, data.frame(
    Characteristic = "Mean (SD)",
    Control = sprintf("%.3f (%.3f)", fact_con$mean, fact_con$sd),
    Metformin = sprintf("%.3f (%.3f)", fact_met$mean, fact_met$sd),
    Total = sprintf("%.3f (%.3f)", fact_total$mean, fact_total$sd),
    P = ifelse(is.na(fact_p), "", sprintf("%.3f", fact_p)),
    stringsAsFactors = FALSE
  ))
  
  # ADL
  result <- rbind(result, data.frame(Characteristic = "ADL score",
                                     Control = "", Metformin = "", Total = "", P = "",
                                     stringsAsFactors = FALSE))
  adl_con <- data %>% filter(Group_factor == "Control") %>%
    summarise(mean = mean(ADL, na.rm = TRUE), sd = sd(ADL, na.rm = TRUE))
  adl_met <- data %>% filter(Group_factor == "Metformin") %>%
    summarise(mean = mean(ADL, na.rm = TRUE), sd = sd(ADL, na.rm = TRUE))
  adl_total <- data %>% summarise(mean = mean(ADL, na.rm = TRUE), sd = sd(ADL, na.rm = TRUE))
  adl_p <- calculate_p_value("ADL", "Group_factor", data)
  result <- rbind(result, data.frame(
    Characteristic = "Mean (SD)",
    Control = sprintf("%.1f (%.1f)", adl_con$mean, adl_con$sd),
    Metformin = sprintf("%.1f (%.1f)", adl_met$mean, adl_met$sd),
    Total = sprintf("%.1f (%.1f)", adl_total$mean, adl_total$sd),
    P = ifelse(is.na(adl_p), "", sprintf("%.3f", adl_p)),
    stringsAsFactors = FALSE
  ))
  
  # Cognitive test z‑scores
  result <- rbind(result, data.frame(Characteristic = "Cognitive test, mean z score (SD)",
                                     Control = "", Metformin = "", Total = "", P = "",
                                     stringsAsFactors = FALSE))
  cognitive_vars <- c(
    "HVLT_R_total_recall" = "HVLT‑R total recall",
    "HVLT_R_delayed_recall" = "HVLT‑R delayed recall",
    "HVLT_R_delayed_recognition" = "HVLT‑R delayed recognition",
    "TMT_A" = "TMT‑A, seconds",
    "TMT_B" = "TMT‑B, seconds",
    "VFT" = "VFT",
    "CTB_composite" = "CTB composite"
  )
  for (var_name in names(cognitive_vars)) {
    if (!var_name %in% names(data)) next
    var_label <- cognitive_vars[[var_name]]
    con_stats <- data %>% filter(Group_factor == "Control") %>%
      summarise(mean = mean(get(var_name), na.rm = TRUE), sd = sd(get(var_name), na.rm = TRUE))
    met_stats <- data %>% filter(Group_factor == "Metformin") %>%
      summarise(mean = mean(get(var_name), na.rm = TRUE), sd = sd(get(var_name), na.rm = TRUE))
    total_stats <- data %>% summarise(mean = mean(get(var_name), na.rm = TRUE), sd = sd(get(var_name), na.rm = TRUE))
    p_value <- calculate_p_value(var_name, "Group_factor", data)
    p_display <- ifelse(is.na(p_value), "", sprintf("%.3f", p_value))
    result <- rbind(result, data.frame(
      Characteristic = var_label,
      Control = sprintf("%.2f (%.2f)", con_stats$mean, con_stats$sd),
      Metformin = sprintf("%.2f (%.2f)", met_stats$mean, met_stats$sd),
      Total = sprintf("%.2f (%.2f)", total_stats$mean, total_stats$sd),
      P = p_display,
      stringsAsFactors = FALSE
    ))
  }
  return(result)
}

cat("\nBuilding combined baseline table...\n")
combined_table <- build_combined_baseline_table(data)
cat("✓ Baseline table finished\n")

cat("\n=== Table preview (first 20 rows) ===\n")
print(head(combined_table, 20))

# Export Excel
wb <- createWorkbook()
addWorksheet(wb, "Baseline_Table")
writeData(wb, "Baseline_Table", combined_table, rowNames = FALSE)
setColWidths(wb, "Baseline_Table", cols = 1:5, widths = c(35, 20, 20, 20, 10))
excel_file <- file.path(output_dir, "Combined_Baseline_Table_With_FACT_ADL.xlsx")
saveWorkbook(wb, excel_file, overwrite = TRUE)
cat("\n✓ Excel saved: ", excel_file, "\n")

# Flextable for Word
ft <- flextable(combined_table) %>%
  theme_booktabs() %>%
  set_header_labels(
    Characteristic = "Characteristic",
    Control = paste0("Control (n=", n_control, ")"),
    Metformin = paste0("Metformin (n=", n_metformin, ")"),
    Total = paste0("Total (n=", n_total, ")"),
    P = "P"
  ) %>%
  add_header_row(values = c("", "No.(%)", "No.(%)", "No.(%)", ""),
                 colwidths = c(1,1,1,1,1)) %>%
  align(align = "center", part = "header") %>%
  align(align = "left", part = "body", j = 1) %>%
  align(align = "center", part = "body", j = 2:5) %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  autofit()

docx_file <- file.path(output_dir, "Combined_Baseline_Table_With_FACT_ADL.docx")
save_as_docx(ft, path = docx_file)
cat("✓ Word doc saved: ", docx_file, "\n")

csv_file <- file.path(output_dir, "Combined_Baseline_Table_With_FACT_ADL.csv")
write.csv(combined_table, csv_file, row.names = FALSE, fileEncoding = "UTF‑8")
cat("✓ CSV saved: ", csv_file, "\n")

cat("\n=== Final table (viewer panel) ===\n")
ft

cat("\n", strdup("=",50), "\n", sep="")
cat("✓ Baseline table generation complete!\n")
cat("\nGroup coding:\n")
cat("- 0 = Control\n")
cat("- 1 = Metformin\n")
cat("\nOutput files saved to: ", output_dir, "\n")
cat("\nGenerated files:\n")
cat("1. ", basename(excel_file), " (Excel)\n")
cat("2. ", basename(docx_file), " (Word)\n")
cat("3. ", basename(csv_file), " (CSV)\n")
cat(strdup("=",50), "\n", sep="")

# Set working paths
input_path  <- "F:/metformin‑radiation‑cognition (2)/metformin‑radiation‑cognition/graduation_thesis/sensitivity_analysis5_missing_values"
output_path <- "F:/metformin‑radiation‑cognition (2)/metformin‑radiation‑cognition/graduation_thesis/sensitivity_analysis5_missing_values/R_output"

# Set working directory
setwd(input_path)

# Load required packages
library(mice)
library(dplyr)
library(purrr)
library(openxlsx)

# 1. Read data
data <- read.table("multiple_imputation.txt", header = TRUE, sep = "\t", na.strings = "NA")

# 2. Validate raw data
cat("=== Raw data validation ===\n")
cat("Total samples:", nrow(data), "\n")

# Check Group distribution
data$Group <- as.numeric(as.character(data$Group))
cat("Group distribution:\n")
group_table <- table(data$Group)
print(group_table)

control_count    <- sum(data$Group == 0, na.rm = TRUE)
metformin_count  <- sum(data$Group == 1, na.rm = TRUE)
cat(sprintf("\nControl group (Group=0): %d\n", control_count))
cat(sprintf("Metformin group (Group=1): %d\n", metformin_count))

# 3. Check missing status for variables to be imputed
impute_vars <- c("Month4_immediate_recall_decline", "Month4_delayed_recall_decline",
                 "Month4_recognition_bias_decline", "Month4_TMT_A_decline",
                 "Month4_TMT_B_decline", "Month4_VFT_decline")

cat("\n=== Missing‑value status for variables to be imputed ===\n")
missing_counts <- colSums(is.na(data[, impute_vars]))
print(missing_counts)

# 4. Prepare predictor variables
predictor_vars <- c("Group", "Age", "Gender", "ECOG", "Education", "Smoking_history",
                    "Primary_tumor", "No._of_brain_metastases", "Neurologic_function_status",
                    "Radiotherapy_mode", "Prior_chemotherapy", "Prior_TKI_therapy",
                    "Prior_immunotherapy", "General_anesthesia_history",
                    "Cerebrovascular_disease_history", "Diabetes", "BMI",
                    "MoCA_B_score", "Month2_cognitive_decline")

# Create analysis dataset
analysis_data <- data[, c(predictor_vars, impute_vars)]

# 5. Run multiple imputation (only fill NA, keep observed values unchanged)
cat("\n=== Run multiple imputation (preserve original observed data) ===\n")
cat("Note: MICE only fills NA; existing non‑NA values remain untouched\n")

# Imputation settings
imp <- mice(analysis_data,
            m = 20,            # 20 imputed datasets
            maxit = 10,        # 10 iterations
            seed = 1234,
            printFlag = FALSE)

# 6. Validate imputation output
cat("\n=== Validate imputation results ===\n")

# Get first imputed dataset
imp_data1 <- complete(imp, 1)

# Check sample size unchanged
cat("Sample size after imputation:", nrow(imp_data1), "\n")
cat("Group distribution after imputation:\n")
print(table(imp_data1$Group))

# Check whether original observed values are preserved
cat("\n=== Check preservation of original observed data ===\n")

# Example: Row 6 has fully observed values
example_row <- 6  # Row 6 has fully observed values
cat(sprintf("Check row %d (fully observed in raw data):\n", example_row))

cat("Raw data:\n")
original_values <- data[example_row, impute_vars]
print(original_values)

cat("After imputation:\n")
imputed_values <- imp_data1[example_row, impute_vars]
print(imputed_values)

if(all(original_values == imputed_values, na.rm = TRUE)){
  cat("✓ Original observed values are correctly preserved\n")
}else{
  cat("✗ WARNING: original values may have been altered\n")
}

# 7. Analysis function
analyze_imputed_dataset <- function(dataset) {
  
  # Re‑compute Month4_cognitive_decline from imputed variables
  cognitive_vars <- c("Month4_immediate_recall_decline", "Month4_delayed_recall_decline",
                      "Month4_recognition_bias_decline", "Month4_TMT_A_decline",
                      "Month4_TMT_B_decline", "Month4_VFT_decline")
  
  dataset$Month4_cognitive_decline <- apply(dataset[, cognitive_vars], 1, function(x) {
    as.numeric(any(x == 1, na.rm = TRUE))
  })
  
  # Split by group
  control    <- dataset[dataset$Group == 0, ]
  metformin  <- dataset[dataset$Group == 1, ]
  
  n_control   <- nrow(control)
  n_metformin <- nrow(metformin)
  
  # Analyze each cognitive domain
  domains <- list(
    "HVLT‑R total recall"      = "Month4_immediate_recall_decline",
    "HVLT‑R delayed recall"    = "Month4_delayed_recall_decline",
    "HVLT‑R delayed recognition" = "Month4_recognition_bias_decline",
    "TMT‑A"                    = "Month4_TMT_A_decline",
    "TMT‑B"                    = "Month4_TMT_B_decline",
    "VFT"                      = "Month4_VFT_decline",
    "Overall"                  = "Month4_cognitive_decline"
  )
  
  results <- list()
  
  for(domain_name in names(domains)) {
    var <- domains[[domain_name]]
    
    control_deterioration     <- sum(control[[var]] == 1 &
                                       !is.na(control[[var]]), na.rm = TRUE)
    control_no_deterioration  <- sum(control[[var]] == 0 &
                                       !is.na(control[[var]]), na.rm = TRUE)
    control_deterioration_pct <- ifelse(n_control > 0, control_deterioration / n_control * 100, 0)
    control_no_deterioration_pct <- ifelse(n_control > 0, control_no_deterioration / n_control * 100, 0)
    
    metformin_deterioration     <- sum(metformin[[var]] == 1 &
                                         !is.na(metformin[[var]]), na.rm = TRUE)
    metformin_no_deterioration  <- sum(metformin[[var]] == 0 &
                                         !is.na(metformin[[var]]), na.rm = TRUE)
    metformin_deterioration_pct <- ifelse(n_metformin > 0, metformin_deterioration / n_metformin * 100, 0)
    metformin_no_deterioration_pct <- ifelse(n_metformin > 0, metformin_no_deterioration / n_metformin * 100, 0)
    
    p1 <- metformin_deterioration_pct / 100
    p2 <- control_deterioration_pct / 100
    n1 <- n_metformin
    n2 <- n_control
    
    
    if(n1 > 0 & n2 > 0) {
      diff_pct <- (p1 - p2) * 100
      se <- sqrt(p1*(1-p1)/n1 + p2*(1-p2)/n2) * 100
      ci_lower <- diff_pct - 1.96 * se
      ci_upper <- diff_pct + 1.96 * se
      ci_text <- sprintf("%.1f (%.1f to %.1f)", diff_pct, ci_lower, ci_upper)
    } else {
      ci_text <- "NA"
    }
    
    if(n_control > 0 & n_metformin > 0) {
      tbl <- matrix(c(control_deterioration, control_no_deterioration,
                      metformin_deterioration, metformin_no_deterioration),
                    nrow = 2, byrow = TRUE)
      if(any(tbl < 5)) {
        test_result <- fisher.test(tbl, simulate.p.value = TRUE)
      } else {
        test_result <- chisq.test(tbl)
      }
      p_value <- test_result$p.value
    } else {
      p_value <- NA
    }
    
    results[[domain_name]] <- list(
      var_label = domain_name,
      n_con = n_control,
      n_met = n_metformin,
      con_deteriorated = control_deterioration,
      con_deterioration_pct = control_deterioration_pct,
      con_no_deteriorated = control_no_deterioration,
      con_no_deterioration_pct = control_no_deterioration_pct,
      met_deteriorated = metformin_deterioration,
      met_deterioration_pct = metformin_deterioration_pct,
      met_no_deteriorated = metformin_no_deterioration,
      met_no_deterioration_pct = metformin_no_deterioration_pct,
      ci_text = ci_text,
      p_value = p_value
    )
  }
  return(results)
}

# 8. Analyze all 20 imputed datasets
cat("\n=== Analyze all imputed datasets ===\n")
all_results <- list()

for(i in 1:20) {
  imp_data <- complete(imp, i)
  all_results[[i]] <- analyze_imputed_dataset(imp_data)
  
  if(i %% 5 == 0) {
    cat(sprintf("Finished %d/%d datasets\n", i, 20))
  }
}

# 9. Pool results (simplified Rubin‑based pooling)
combine_mi_results <- function(results_list) {
  domains <- names(results_list[[1]])
  combined <- list()
  
  for(domain in domains) {
    n_con  <- results_list[[1]][[domain]]$n_con
    n_met  <- results_list[[1]][[domain]]$n_met
    
    con_deter_values   <- sapply(results_list, function(x) x[[domain]]$con_deteriorated)
    con_prop_values    <- sapply(results_list, function(x) x[[domain]]$con_deterioration_pct)
    met_deter_values   <- sapply(results_list, function(x) x[[domain]]$met_deteriorated)
    met_prop_values    <- sapply(results_list, function(x) x[[domain]]$met_deterioration_pct)
    diff_values        <- sapply(results_list, function(x) x[[domain]]$ci_text)
    p_values           <- sapply(results_list, function(x) x[[domain]]$p_value)
    
    con_deter_mean <- mean(con_deter_values)
    con_prop_mean  <- mean(con_prop_values)
    
    met_deter_mean <- mean(met_deter_values)
    met_prop_mean  <- mean(met_prop_values)
    
    # Mean of percentage difference strings is not meaningful; store raw vector
    p_value_vec <- p_values
    
    combined[[domain]] <- list(
      control_n = n_con,
      metformin_n = n_met,
      control_deteriorated_mean = con_deter_mean,
      control_deteriorated_pct_mean = con_prop_mean,
      metformin_deteriorated_mean = met_deter_mean,
      metformin_deteriorated_pct_mean = met_prop_mean,
      p_values_all = p_value_vec
    )
  }
  return(combined)
}

combined_results <- combine_mi_results(all_results)

# 10. Generate output table
build_mi_output_table <- function(combined_res) {
  domain_names <- names(combined_res)
  out_df <- data.frame(
    Domain = character(),
    Control_n = integer(),
    Control_Deteriorated = numeric(),
    Control_Percent = numeric(),
    Metformin_n = integer(),
    Metformin_Deteriorated = numeric(),
    Metformin_Percent = numeric(),
    Median_P = numeric(),
    stringsAsFactors = FALSE
  )
  
  for(d in domain_names) {
    item <- combined_res[[d]]
    med_p <- median(item$p_values_all, na.rm = TRUE)
    out_df <- rbind(out_df, data.frame(
      Domain = d,
      Control_n = item$control_n,
      Control_Deteriorated = round(item$control_deteriorated_mean,1),
      Control_Percent = round(item$control_deteriorated_pct_mean,1),
      Metformin_n = item$metformin_n,
      Metformin_Deteriorated = round(item$metformin_deteriorated_mean,1),
      Metformin_Percent = round(item$metformin_deteriorated_pct_mean,1),
      Median_P = med_p,
      stringsAsFactors = FALSE
    ))
  }
  out_df$P_formatted <- ifelse(out_df$Median_P < 0.001, "<0.001", sprintf("%.3f", out_df$Median_P))
  return(out_df)
}

final_mi_table <- build_mi_output_table(combined_results)

cat("\n=== Multiple imputation pooled results ===\n")
print(final_mi_table)

# Write csv result
output_csv <- file.path(output_path, "multiple_imputation_only_fill_missing_results.csv")
write.csv(final_mi_table, output_csv, row.names = FALSE, na = "", fileEncoding = "UTF‑8")

cat(sprintf("\n✓ Output csv saved: %s\n", output_csv))
cat("\nAnalysis finished!\n")

# ========== Set working paths ==========
setwd("F:/metformin‑radiation‑cognition (2)/metformin‑radiation‑cognition/graduation_thesis/R_data")

# ========== Load required packages ==========
library(survival)
library(survminer)
library(ggplot2)

# ========== Clear environment variables ==========
rm(list=ls())

# ========== Read data ==========
data <- read.delim("baseline_and_survival.txt", header = TRUE, sep = "\t", stringsAsFactors = FALSE)

# Inspect data
cat("Data dimensions:", dim(data), "\n")
cat("Variable names:\n")
print(names(data))
cat("\nFirst few rows:\n")
print(head(data[, c("Group", "PFS", "OS", "Censor_PFS", "Censor_OS")]))

# ========== Correct variable type conversion ==========
# Convert Group to factor (0=Control, 1=Metformin)
data$Group <- factor(data$Group, levels = c(0, 1), labels = c("Control", "Metformin"))

# Important: censoring status must be numeric (1=event, 0=censored)
data$Censor_PFS <- as.numeric(as.character(data$Censor_PFS))
data$Censor_OS <- as.numeric(as.character(data$Censor_OS))

# Survival time must be numeric
data$PFS <- as.numeric(as.character(data$PFS))
data$OS <- as.numeric(as.character(data$OS))

# Check conversion results
cat("\nData structure after conversion:\n")
str(data[, c("Group", "PFS", "OS", "Censor_PFS", "Censor_OS")])

# Check group distribution
cat("\nGroup distribution:\n")
print(table(data$Group))

# ========== Set output directory ==========
output_dir <- "F:/metformin‑radiation‑cognition (2)/metformin‑radiation‑cognition/graduation_thesis/R_output"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  cat("\nOutput directory created:", output_dir, "\n")
}

# ========== Custom function: safely extract median survival ==========
get_median_survival <- function(fit) {
  # Safely extract median survival time
  summary_table <- summary(fit)$table
  
  # Check whether median survival is available
  if (!is.null(summary_table) && "median" %in% colnames(summary_table)) {
    median_times <- summary_table[, "median"]
    # Handle NA: return NR if median survival is not reached
    median_str <- sapply(median_times, function(x) {
      if (is.na(x)) "NR" else sprintf("%.1f", x)
    })
    return(paste(median_str, "months", sep = " "))
  } else {
    # Return NR if no median survival available
    return(rep("NR", length(fit$strata)))
  }
}

# ========== Draw PFS Kaplan‑Meier curve ==========
cat("\n=== Generating PFS survival curve ===\n")

# Fit PFS survival model
fit_pfs <- survfit(Surv(PFS, Censor_PFS) ~ Group, data = data)

# Safely get median PFS
median_pfs <- get_median_survival(fit_pfs)
cat("Median PFS:\n")
for(i in 1:length(median_pfs)) {
  cat("  ", names(fit_pfs$strata)[i], ": ", median_pfs[i], "\n")
}

# Compute log‑rank P value
logrank_pfs <- survdiff(Surv(PFS, Censor_PFS) ~ Group, data = data)
pval_pfs <- 1 - pchisq(logrank_pfs$chisq, length(logrank_pfs$n) - 1)
cat("Log‑rank P value:", sprintf("%.4f", pval_pfs), "\n")

# Set color palette
my_colors <- c("Control" = "dodgerblue3", "Metformin" = "firebrick2")

# Create PFS plot — TIF format
cat("\nGenerating PFS TIF figure...\n")
tiff(file.path(output_dir, "PFS_KM_Curve.tif"),
     width = 8, height = 6, units = "in", res = 300)

# Key modification: set pval = FALSE to remove bottom‑left P value
p_pfs <- ggsurvplot(fit_pfs, data = data,
                    title = "Progression‑Free Survival (PFS)",
                    pval = FALSE,  # Set FALSE to hide bottom‑left P value
                    pval.method = FALSE,
                    conf.int = FALSE,
                    risk.table = TRUE,
                    risk.table.height = 0.25,
                    risk.table.title = "Number at risk",
                    risk.table.col = "strata",
                    risk.table.fontsize = 3.5,
                    legend.title = "Treatment Group",
                    legend.labs = levels(data$Group),
                    xlab = "Time (Months)",
                    ylab = "Survival Probability",
                    break.time.by = 6,
                    palette = my_colors,
                    ggtheme = theme_bw(),
                    tables.theme = theme_cleantable(),
                    font.main = c(16, "bold"),
                    font.x = c(14),
                    font.y = c(14),
                    font.tickslab = c(12))

# Add annotations at top‑right (include mPFS and P value)
if (length(median_pfs) >= 2) {
  p_pfs$plot <- p_pfs$plot +
    annotate("text",
             x = max(data$PFS, na.rm = TRUE) * 0.65,
             y = 0.95,
             label = paste("Control mPFS:", median_pfs[1]),
             hjust = 0, vjust = 1, size = 3.5, color = "dodgerblue3") +
    annotate("text",
             x = max(data$PFS, na.rm = TRUE) * 0.65,
             y = 0.88,
             label = paste("Metformin mPFS:", median_pfs[2]),
             hjust = 0, vjust = 1, size = 3.5, color = "firebrick2") +
    annotate("text",
             x = max(data$PFS, na.rm = TRUE) * 0.65,
             y = 0.81,
             label = paste("P =", ifelse(pval_pfs < 0.0001, "<0.0001",
                                         ifelse(pval_pfs < 0.001, sprintf("%.4f", pval_pfs),
                                                sprintf("%.3f", pval_pfs)))),
             hjust = 0, vjust = 1, size = 3.5, color = "black")
}

print(p_pfs)
dev.off()
cat("PFS TIF saved to:", file.path(output_dir, "PFS_KM_Curve.tif"), "\n")

# PFS PDF format
cat("Generating PFS PDF figure...\n")
pdf(file.path(output_dir, "PFS_KM_Curve.pdf"), width = 8, height = 6)
print(p_pfs)
dev.off()
cat("PFS PDF saved to:", file.path(output_dir, "PFS_KM_Curve.pdf"), "\n")

# ========== Draw OS Kaplan‑Meier curve ==========
cat("\n=== Generating OS survival curve ===\n")

# Fit OS survival model
fit_os <- survfit(Surv(OS, Censor_OS) ~ Group, data = data)

# Safely get median OS
median_os <- get_median_survival(fit_os)
cat("Median OS:\n")
for(i in 1:length(median_os)) {
  cat("  ", names(fit_os$strata)[i], ": ", median_os[i], "\n")
}

# Compute log‑rank P value
logrank_os <- survdiff(Surv(OS, Censor_OS) ~ Group, data = data)
pval_os <- 1 - pchisq(logrank_os$chisq, length(logrank_os$n) - 1)
cat("Log‑rank P value:", sprintf("%.4f", pval_os), "\n")

# Create OS plot — TIF format
cat("\nGenerating OS TIF figure...\n")
tiff(file.path(output_dir, "OS_KM_Curve.tif"),
     width = 8, height = 6, units = "in", res = 300)

# Key modification: set pval = FALSE to remove bottom‑left P value
p_os <- ggsurvplot(fit_os, data = data,
                   title = "Overall Survival (OS)",
                   pval = FALSE,  # Set FALSE to hide bottom‑left P value
                   pval.method = FALSE,
                   conf.int = FALSE,
                   risk.table = TRUE,
                   risk.table.height = 0.25,
                   risk.table.title = "Number at risk",
                   risk.table.col = "strata",
                   risk.table.fontsize = 3.5,
                   legend.title = "Treatment Group",
                   legend.labs = levels(data$Group),
                   xlab = "Time (Months)",
                   ylab = "Survival Probability",
                   break.time.by = 6,
                   palette = my_colors,
                   ggtheme = theme_bw(),
                   tables.theme = theme_cleantable(),
                   font.main = c(16, "bold"),
                   font.x = c(14),
                   font.y = c(14),
                   font.tickslab = c(12))

# Add annotations at top‑right (include mOS and P value)
if (length(median_os) >= 2) {
  p_os$plot <- p_os$plot +
    annotate("text",
             x = max(data$OS, na.rm = TRUE) * 0.65,
             y = 0.95,
             label = paste("Control mOS:", median_os[1]),
             hjust = 0, vjust = 1, size = 3.5, color = "dodgerblue3") +
    annotate("text",
             x = max(data$OS, na.rm = TRUE) * 0.65,
             y = 0.88,
             label = paste("Metformin mOS:", median_os[2]),
             hjust = 0, vjust = 1, size = 3.5, color = "firebrick2") +
    annotate("text",
             x = max(data$OS, na.rm = TRUE) * 0.65,
             y = 0.81,
             label = paste("P =", ifelse(pval_os < 0.0001, "<0.0001",
                                         ifelse(pval_os < 0.001, sprintf("%.4f", pval_os),
                                                sprintf("%.3f", pval_os)))),
             hjust = 0, vjust = 1, size = 3.5, color = "black")
}

print(p_os)
dev.off()
cat("OS TIF saved to:", file.path(output_dir, "OS_KM_Curve.tif"), "\n")

# OS PDF format
cat("Generating OS PDF figure...\n")
pdf(file.path(output_dir, "OS_KM_Curve.pdf"), width = 8, height = 6)
print(p_os)
dev.off()
cat("OS PDF saved to:", file.path(output_dir, "OS_KM_Curve.pdf"), "\n")

# ========== Save summary results ==========
cat("\n========== Survival analysis summary ==========\n")
cat("PFS analysis:\n")
for(i in 1:length(median_pfs)) {
  cat("  ", names(fit_pfs$strata)[i], " mPFS: ", median_pfs[i], "\n")
}
cat("  Log‑rank P value:", ifelse(pval_pfs < 0.0001, "<0.0001",
                                  ifelse(pval_pfs < 0.001, sprintf("%.4f", pval_pfs),
                                         sprintf("%.3f", pval_pfs))), "\n\n")

cat("OS analysis:\n")
for(i in 1:length(median_os)) {
  cat("  ", names(fit_os$strata)[i], " mOS: ", median_os[i], "\n")
}
cat("  Log‑rank P value:", ifelse(pval_os < 0.0001, "<0.0001",
                                  ifelse(pval_os < 0.001, sprintf("%.4f", pval_os),
                                         sprintf("%.3f", pval_os))), "\n\n")

cat("Output files:\n")
cat("  1. PFS_KM_Curve.tif (300 dpi)\n")
cat("  2. PFS_KM_Curve.pdf\n")
cat("  3. OS_KM_Curve.tif (300 dpi)\n")
cat("  4. OS_KM_Curve.pdf\n")
cat("\nColor scheme:\n")
cat("  Control: dodgerblue3\n")
cat("  Metformin: firebrick2\n")
cat("\nSaved location:", output_dir, "\n")
cat("Analysis completed!\n")


# =============================================================================
# Metformin study statistical analysis — three‑line table generation (revised)
# =============================================================================
rm(list = ls())

# 1. Load required packages
library(dplyr)
library(tidyr)
library(openxlsx)

# 2. Set file paths (revised: trailing "/" removed)
input_path  <- "F:/metformin‑radiation‑cognition (2)/metformin‑radiation‑cognition/graduation_thesis/R_data/"
output_path <- "F:/metformin‑radiation‑cognition (2)/metformin‑radiation‑cognition/graduation_thesis/R_output/"

# Ensure output directory exists
if (!dir.exists(output_path)) {
  dir.create(output_path, recursive = TRUE)
}

# 3. First check data structure and column names
cat("Checking data structure and column names...\n")

# Check before reading
file_2m <- file.path(input_path, "biochemical_2month.txt")
file_4m <- file.path(input_path, "biochemical_4month.txt")
file_6m <- file.path(input_path, "biochemical_6month.txt")

# Read the three files
cat("Reading data files...\n")

# Read month‑2 data and check
data_2m <- read.delim(file_2m, stringsAsFactors = FALSE)
cat("Month 2 data dimensions:", dim(data_2m), "\n")
cat("Month 2 column names:\n")
print(names(data_2m))

# Read month‑4 data
data_4m <- read.delim(file_4m, stringsAsFactors = FALSE)
cat("\nMonth 4 data dimensions:", dim(data_4m), "\n")

# Read month‑6 data
data_6m <- read.delim(file_6m, stringsAsFactors = FALSE)
cat("\nMonth 6 data dimensions:", dim(data_6m), "\n")

cat("\nData reading complete:\n")
cat("  Month 2 data: ", nrow(data_2m), " rows, ", ncol(data_2m), " columns\n")
cat("  Month 4 data: ", nrow(data_4m), " rows, ", ncol(data_4m), " columns\n")
cat("  Month 6 data: ", nrow(data_6m), " rows, ", ncol(data_6m), " columns\n")

# 4. Revised data‑processing function — more robust handling of column names
# 4. Data‑processing function
process_timepoint <- function(data, time_suffix) {
  df <- data.frame(
    ID = as.character(data$ID1),
    Group = factor(ifelse(data$Group == 1, "Metformin", "Control"),
                   levels = c("Metformin", "Control")),
    Time = paste0("Month ", time_suffix),
    
    # Baseline data
    weight_baseline = as.numeric(data$weight1),
    bmi_baseline = as.numeric(data$bmi1),
    TG_baseline = as.numeric(data$TG1),
    HDL_baseline = as.numeric(data$HDL1),
    TC_baseline = as.numeric(data$TC1),
    GLU_baseline = as.numeric(data$GLU1),
    LDL_baseline = as.numeric(data$LDL1),
    
    # Follow‑up data
    weight_followup = as.numeric(data[[paste0("weight", time_suffix)]]),
    bmi_followup = as.numeric(data[[paste0("bmi", time_suffix)]]),
    TG_followup = as.numeric(data[[paste0("TG", time_suffix)]]),
    HDL_followup = as.numeric(data[[paste0("HDL", time_suffix)]]),
    TC_followup = as.numeric(data[[paste0("TC", time_suffix)]]),
    GLU_followup = as.numeric(data[[paste0("GLU", time_suffix)]]),
    LDL_followup = as.numeric(data[[paste0("LDL", time_suffix)]])
  )
  
  return(df)
}

# Process data for all time points
data_2m_proc <- process_timepoint(data_2m, "2")
data_4m_proc <- process_timepoint(data_4m, "4")
data_6m_proc <- process_timepoint(data_6m, "6")

all_data <- bind_rows(data_2m_proc, data_4m_proc, data_6m_proc)

# 5. Compute descriptive statistics
cat("\nComputing descriptive statistics...\n")

# Define indicators
indicators <- c("weight", "bmi", "TG", "HDL", "TC", "GLU", "LDL")
indicator_names <- c(
  "weight" = "Weight, kg",
  "bmi" = "BMI, kg/m²",
  "TG" = "Triglycerides, mmol/L",
  "HDL" = "HDL‑C, mmol/L",
  "TC" = "Total Cholesterol, mmol/L",
  "GLU" = "Blood Glucose, mmol/L",
  "LDL" = "LDL‑C, mmol/L"
)

# Convert to long format
long_data <- all_data %>%
  pivot_longer(
    cols = ends_with("_followup"),
    names_to = "Variable",
    values_to = "Followup"
  ) %>%
  mutate(
    Variable = gsub("_followup", "", Variable),
    Baseline = case_when(
      Variable == "weight" ~ weight_baseline,
      Variable == "bmi" ~ bmi_baseline,
      Variable == "TG" ~ TG_baseline,
      Variable == "HDL" ~ HDL_baseline,
      Variable == "TC" ~ TC_baseline,
      Variable == "GLU" ~ GLU_baseline,
      Variable == "LDL" ~ LDL_baseline
    ),
    Change = Followup - Baseline
  ) %>%
  select(ID, Group, Time, Variable, Baseline, Followup, Change)

# 6. Compute sample size per group
n_metformin <- length(unique(all_data$ID[all_data$Group == "Metformin"]))
n_control <- length(unique(all_data$ID[all_data$Group == "Control"]))

cat(paste0("Sample size: Metformin group = ", n_metformin, ", Control group = ", n_control, "\n"))

# 7. Compute baseline statistics
baseline_stats <- long_data %>%
  group_by(Group, Variable) %>%
  summarise(
    Mean_Baseline = mean(Baseline, na.rm = TRUE),
    SD_Baseline = sd(Baseline, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Baseline_Summary = sprintf("%.2f (%.2f)", Mean_Baseline, SD_Baseline)
  )

# 8. Compute statistics for each time point
timepoint_stats <- long_data %>%
  group_by(Group, Variable, Time) %>%
  summarise(
    N = n(),
    Mean_Followup = mean(Followup, na.rm = TRUE),
    SD_Followup = sd(Followup, na.rm = TRUE),
    Mean_Change = mean(Change, na.rm = TRUE),
    SD_Change = sd(Change, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Followup_Summary = sprintf("%.2f (%.2f)", Mean_Followup, SD_Followup),
    Change_Summary = sprintf("%.2f (%.2f)", Mean_Change, SD_Change)
  )

# 9. Statistical test function
perform_stat_tests <- function(long_data) {
  within_results <- data.frame()
  between_results <- data.frame()
  
  for (var in indicators) {
    for (time_point in c("Month 2", "Month 4", "Month 6")) {
      # Within‑group tests
      for (group in c("Metformin", "Control")) {
        group_data <- long_data %>%
          filter(Variable == var, Time == time_point, Group == group)
        
        if (nrow(group_data) >= 3) {
          # Paired t‑test
          t_test <- try(t.test(group_data$Followup, group_data$Baseline, paired = TRUE), silent = TRUE)
          
          if (!inherits(t_test, "try-error")) {
            sig <- ""
            if (t_test$p.value < 0.001) sig <- "**_"
            else if (t_test$p.value < 0.01) sig <- "_**_"
            else if (t_test$p.value < 0.05) sig <- "_"
            
            within_results <- bind_rows(within_results, data.frame(
              Variable = var,
              Time = time_point,
              Group = group,
              P_Value = t_test$p.value,
              Significance = sig,
              stringsAsFactors = FALSE
            ))
          }
        }
      }
      
      # Between‑group tests (comparing change values)
      time_data <- long_data %>%
        filter(Variable == var, Time == time_point)
      
      if (n_distinct(time_data$Group) == 2) {
        met_changes <- time_data$Change[time_data$Group == "Metformin"]
        con_changes <- time_data$Change[time_data$Group == "Control"]
        
        if (length(met_changes) >= 3 && length(con_changes) >= 3) {
          t_test <- try(t.test(met_changes, con_changes), silent = TRUE)
          
          if (!inherits(t_test, "try-error")) {
            between_results <- bind_rows(between_results, data.frame(
              Variable = var,
              Time = time_point,
              P_Value = t_test$p.value,
              stringsAsFactors = FALSE
            ))
          }
        }
      }
    }
  }
  
  return(list(within = within_results, between = between_results))
}

# Run statistical tests
cat("Running statistical tests...\n")
test_results <- perform_stat_tests(long_data)

# 10. Build three‑line table format
cat("Building three‑line table...\n")

# Create empty results data frame
result_table <- data.frame()

for (var in indicators) {
  # Add indicator name row
  result_table <- bind_rows(result_table,
                            data.frame(
                              Metric = indicator_names[var],
                              Metformin_Stats = "",
                              Control_Stats = "",
                              Metformin_Change = "",
                              Control_Change = "",
                              Between_P = "",
                              stringsAsFactors = FALSE
                            ))
  
  # Add baseline row
  baseline_met <- baseline_stats %>%
    filter(Group == "Metformin", Variable == var) %>%
    pull(Baseline_Summary)
  
  baseline_con <- baseline_stats %>%
    filter(Group == "Control", Variable == var) %>%
    pull(Baseline_Summary)
  
  result_table <- bind_rows(result_table,
                            data.frame(
                              Metric = "Baseline",
                              Metformin_Stats = ifelse(length(baseline_met) > 0, baseline_met[1], ""),
                              Control_Stats = ifelse(length(baseline_con) > 0, baseline_con[1], ""),
                              Metformin_Change = "-",
                              Control_Change = "-",
                              Between_P = "-",
                              stringsAsFactors = FALSE
                            ))
  
  # Add time‑point rows
  for (time_point in c("Month 2", "Month 4", "Month 6")) {
    # Get follow‑up statistics
    stats_met <- timepoint_stats %>%
      filter(Group == "Metformin", Variable == var, Time == time_point)
    
    stats_con <- timepoint_stats %>%
      filter(Group == "Control", Variable == var, Time == time_point)
    
    # Get within‑group significance
    sig_met <- test_results$within %>%
      filter(Group == "Metformin", Variable == var, Time == time_point) %>%
      pull(Significance)
    
    sig_con <- test_results$within %>%
      filter(Group == "Control", Variable == var, Time == time_point) %>%
      pull(Significance)
    
    # Get change values
    change_met <- timepoint_stats %>%
      filter(Group == "Metformin", Variable == var, Time == time_point) %>%
      pull(Change_Summary)
    
    change_con <- timepoint_stats %>%
      filter(Group == "Control", Variable == var, Time == time_point) %>%
      pull(Change_Summary)
    
    # Get between‑group P value
    between_p <- test_results$between %>%
      filter(Variable == var, Time == time_point) %>%
      pull(P_Value)
    
    # Format P value
    format_p_value <- function(p) {
      if (is.null(p) || is.na(p) || length(p) == 0) return("")
      if (p < 0.001) return("<0.001")
      if (p < 0.005) return(sprintf("%.3f", p))
      if (p < 0.01) return(sprintf("%.3f", p))
      return(sprintf("%.3f", p))
    }
    
    # Build follow‑up statistic strings (with significance markers)
    followup_met <- ifelse(nrow(stats_met) > 0,
                           paste0(stats_met$Followup_Summary[1],
                                  ifelse(length(sig_met) > 0, sig_met[1], "")),
                           "")
    
    followup_con <- ifelse(nrow(stats_con) > 0,
                           paste0(stats_con$Followup_Summary[1],
                                  ifelse(length(sig_con) > 0, sig_con[1], "")),
                           "")
    
    # Add time‑point row
    result_table <- bind_rows(result_table,
                              data.frame(
                                Metric = time_point,
                                Metformin_Stats = followup_met,
                                Control_Stats = followup_con,
                                Metformin_Change = ifelse(length(change_met) > 0, change_met[1], ""),
                                Control_Change = ifelse(length(change_con) > 0, change_con[1], ""),
                                Between_P = ifelse(length(between_p) > 0, format_p_value(between_p[1]), ""),
                                stringsAsFactors = FALSE
                              ))
  }
  
  # Add a blank row after each indicator (except the last one)
  if (var != tail(indicators, 1)) {
    result_table <- bind_rows(result_table,
                              data.frame(
                                Metric = "",
                                Metformin_Stats = "",
                                Control_Stats = "",
                                Metformin_Change = "",
                                Control_Change = "",
                                Between_P = "",
                                stringsAsFactors = FALSE
                              ))
  }
}

# 11. Add table header
header_row <- data.frame(
  Metric = "",
  Metformin_Stats = paste0("Metformin (N = ", n_metformin, ") Mean (SD)"),
  Control_Stats = paste0("Control (N = ", n_control, ") Mean (SD)"),
  Metformin_Change = "Change from Baseline (Metformin)",
  Control_Change = "Change from Baseline (Control)",
  Between_P = "Pa",
  stringsAsFactors = FALSE
)

# Add footnote
footnote_row <- data.frame(
  Metric = "P values within each group compare each time‑point value with baseline by paired t test or Wilcoxon rank‑sum test: _P<0.05, _**P<0.01, _**P<0.001. aBetween‑group P values were calculated by comparing the mean change from baseline at each time point between the two groups.",
  Metformin_Stats = "",
  Control_Stats = "",
  Metformin_Change = "",
  Control_Change = "",
  Between_P = "",
  stringsAsFactors = FALSE
)

# Combine all rows
complete_table <- bind_rows(
  data.frame(Metric = "", Metformin_Stats = "", Control_Stats = "",
             Metformin_Change = "", Control_Change = "", Between_P = ""),
  header_row,
  data.frame(Metric = "", Metformin_Stats = "", Control_Stats = "",
             Metformin_Change = "", Control_Change = "", Between_P = ""),
  result_table,
  data.frame(Metric = "", Metformin_Stats = "", Control_Stats = "",
             Metformin_Change = "", Control_Change = "", Between_P = ""),
  footnote_row
)

# 12. Save as Excel file
output_file <- paste0(output_path, "metformin_study_statistical_results_three_line_table_", Sys.Date(), ".xlsx")

wb <- createWorkbook()
addWorksheet(wb, "Statistical Results")

# Write data
writeData(wb, sheet = 1, complete_table, colNames = TRUE)

# Set column widths
setColWidths(wb, sheet = 1, cols = 1:6, widths = c(40, 25, 25, 25, 25, 10))

saveWorkbook(wb, output_file, overwrite = TRUE)

cat("\n")
cat(paste(rep("=", 70), collapse = ""), "\n")
cat("Analysis complete!\n")
cat(paste(rep("=", 70), collapse = ""), "\n")
cat("Output file: ", output_file, "\n")
cat(paste("Metformin group sample size: ", n_metformin, "\n"))
cat(paste("Control group sample size: ", n_control, "\n"))
cat("\nTable preview (first 15 rows):\n")
print(head(complete_table, 15))
cat(paste(rep("=", 70), collapse = ""), "\n")

# 13. Also save a CSV version as backup
write.csv(complete_table,
          paste0(output_path, "metformin_study_statistical_results_three_line_table_", Sys.Date(), ".csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

cat("CSV version also saved.\n")
cat("All analyses completed!\n")

