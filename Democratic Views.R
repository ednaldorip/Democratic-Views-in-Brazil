# =============================================================================
# TYPOLOGY OF DEMOCRATIC CONCEPTIONS IN BRAZIL WITH WEIGHTING
# Based on Kriesi, Saris and Moncagatta (2020)
# =============================================================================

library(tidyverse)
library(haven)
library(ggplot2)
library(reshape2)
library(survey)  # For weighted analysis
library(mokken)

# Import reduced data
data <- readRDS("INCT_ReDem_reduced.rds")


# Verify weighting variable exists
if(!"FATOR_POND" %in% names(data)) {
  stop("FATOR_POND variable not found in database")
}

# Create survey design object
design <- svydesign(ids = ~1, weights = ~FATOR_POND, data = data)

# =============================================================================
# DICHOTOMIZATION AND SCALE CONSTRUCTION
# =============================================================================

# Function to dichotomize (10 = 1, rest = 0)
dichotomize <- function(x) {
  ifelse(x == 10, 1, 0)
}

# Apply dichotomization
variables_of_interest <- c("P10", "P11", "P08", "P06", "P07", "P03", "P02A", 
                           "P14", "P12", "P04", "P05", "P13", "P19", "P09")

for(var in variables_of_interest) {
  if(var %in% names(data)) {
    data[[paste0(var, "_dic")]] <- dichotomize(data[[var]])
  }
}

# Update design with new variables
design <- svydesign(ids = ~1, weights = ~FATOR_POND, data = data)

# Create main scales using weighted means
data$liberal_democracy_scale <- rowMeans(data[, paste0(c("P10", "P11", "P08", "P06", "P07", "P03", "P02A", "P14", "P12", "P04", "P05"), "_dic")], na.rm = TRUE)
data$social_justice_scale <- rowMeans(data[, paste0(c("P13", "P19"), "_dic")], na.rm = TRUE)
data$direct_democracy_scale <- data$P09_dic

# Update design again
design <- svydesign(ids = ~1, weights = ~FATOR_POND, data = data)

# =============================================================================
# MOKKEN SCALE ANALYSIS (HIERARCHICAL VALIDATION)
# =============================================================================

cat("=== MOKKEN SCALE ANALYSIS ===\n")

# Clean environment to avoid conflicts
rm(list = ls(pattern = "^P[0-9]"))

# Prepare variables
liberal_vars <- c("P10", "P11", "P08", "P06", "P07", "P03", "P02A", "P14", "P12", "P04", "P05")
mokken_vars <- paste0(liberal_vars, "_dic")

# Check existence
existing_vars <- mokken_vars[mokken_vars %in% names(data)]

if(length(existing_vars) >= 2) {
  
  cat("Variables for analysis:", length(existing_vars), "\n")
  
  # Extract data safely - without using subset or complex indexing
  temp_data <- data[complete.cases(data[existing_vars]), ]
  
  # Create numeric matrix manually
  mokken_data <- matrix(nrow = nrow(temp_data), ncol = length(existing_vars))
  colnames(mokken_data) <- existing_vars
  
  for(i in 1:length(existing_vars)) {
    mokken_data[, i] <- as.numeric(temp_data[[existing_vars[i]]])
  }
  
  # Convert to clean data frame
  mokken_data <- as.data.frame(mokken_data)
  
  cat("Valid cases:", nrow(mokken_data), "\n")
  
  if(nrow(mokken_data) >= 50) {
    
    # Check variability
    has_var <- sapply(mokken_data, function(x) var(x, na.rm = TRUE) > 0)
    mokken_data <- mokken_data[, has_var, drop = FALSE]
    
    cat("Variables with variability:", ncol(mokken_data), "\n")
    
    if(ncol(mokken_data) >= 2) {
      
      # Try AISP first
      cat("\n--- Automated Item Selection Procedure ---\n")
      aisp_result <- NULL
      try({
        aisp_result <- mokken::aisp(mokken_data, lowerbound = 0.3, verbose = FALSE)
      }, silent = TRUE)
      
      if(!is.null(aisp_result) && length(aisp_result) > 0) {
        cat("Scales identified:", length(aisp_result), "\n")
        for(i in 1:length(aisp_result)) {
          if(length(aisp_result[[i]]) > 1) {
            vars_in_scale <- colnames(mokken_data)[aisp_result[[i]]]
            cat("Scale", i, ":", paste(vars_in_scale, collapse = ", "), "\n")
          }
        }
      } else {
        cat("No strong scale identified (H >= 0.3)\n")
      }
      
      # Calculate H coefficient for complete scale
      cat("\n--- H Coefficient for Complete Scale ---\n")
      h_result <- NULL
      try({
        h_result <- mokken::coefH(mokken_data)
      }, silent = TRUE)
      
      if(!is.null(h_result) && "H" %in% names(h_result)) {
        h_value <- h_result$H
        if(is.numeric(h_value) && length(h_value) == 1) {
          cat("H =", round(h_value, 3), "\n")
          
          if(h_value >= 0.5) {
            cat("Quality: STRONG (H >= 0.5)\n")
          } else if(h_value >= 0.4) {
            cat("Quality: MODERATE (H >= 0.4)\n")
          } else if(h_value >= 0.3) {
            cat("Quality: WEAK (H >= 0.3)\n")
          } else {
            cat("Quality: INADEQUATE (H < 0.3)\n")
          }
        }
        
        # Item coefficients
        if("Hi" %in% names(h_result) && is.numeric(h_result$Hi)) {
          cat("\n--- Coefficients by Item ---\n")
          hi_values <- h_result$Hi
          for(j in 1:length(hi_values)) {
            item_name <- names(hi_values)[j]
            if(is.null(item_name)) item_name <- colnames(mokken_data)[j]
            cat(item_name, ":", round(hi_values[j], 3), "\n")
          }
        }
      }
      
      # Monotonicity check
      cat("\n--- Monotonicity Check ---\n")
      mono_result <- NULL
      try({
        mono_result <- mokken::check.monotonicity(mokken_data, minvi = 0.03)
      }, silent = TRUE)
      
      if(!is.null(mono_result) && "InspectedPairs" %in% names(mono_result)) {
        violations <- sum(mono_result$InspectedPairs$Crit > 40, na.rm = TRUE)
        cat("Significant violations:", violations, "\n")
      }
      
      # Basic statistics (unweighted here - mokken doesn't support weighting)
      cat("\n--- Item Statistics (unweighted) ---\n")
      item_means <- colMeans(mokken_data, na.rm = TRUE) * 100
      for(k in 1:length(item_means)) {
        cat(names(item_means)[k], ":", round(item_means[k], 1), "%\n")
      }
      
    } else {
      cat("Inadequate data: fewer than 2 variables with variability\n")
    }
  } else {
    cat("Sample too small for Mokken analysis (minimum 50 cases)\n")
  }
} else {
  cat("Insufficient variables for Mokken analysis\n")
}

# Calculate Cronbach's Alpha
cat("\n--- Cronbach's Alpha ---\n")
alpha_value <- psych::alpha(mokken_data)$total$raw_alpha
cat("Alpha =", round(alpha_value, 3), "\n")

# =============================================================================
# TYPOLOGY CONSTRUCTION
# =============================================================================

# Identify basic democrats (equality + elections)
data$basic_democrat <- ifelse(data$P10_dic == 1 & data$P02A_dic == 1, 1, 0)

# Classify by dimensions
data$liberal_level <- ifelse(data$basic_democrat == 0, "non_democrat",
                             ifelse(data$liberal_democracy_scale >= 5/11, "maximalist", "minimalist"))

data$social_level <- ifelse(data$social_justice_scale > 0, "social", "non_social")
data$participatory_level <- ifelse(data$direct_democracy_scale == 1, "participatory", "non_participatory")

# Complete typology
data$democracy_typology <- case_when(
  data$liberal_level == "non_democrat" ~ "Non-democrat",
  data$liberal_level == "minimalist" & data$social_level == "non_social" & data$participatory_level == "non_participatory" ~ "Minimalist",
  data$liberal_level == "minimalist" & data$social_level == "social" & data$participatory_level == "non_participatory" ~ "Social Minimalist",
  data$liberal_level == "minimalist" & data$social_level == "non_social" & data$participatory_level == "participatory" ~ "Participatory Minimalist",
  data$liberal_level == "minimalist" & data$social_level == "social" & data$participatory_level == "participatory" ~ "Social-Participatory Minimalist",
  data$liberal_level == "maximalist" & data$social_level == "non_social" & data$participatory_level == "non_participatory" ~ "Maximalist",
  data$liberal_level == "maximalist" & data$social_level == "social" & data$participatory_level == "non_participatory" ~ "Social Maximalist",
  data$liberal_level == "maximalist" & data$social_level == "non_social" & data$participatory_level == "participatory" ~ "Participatory Maximalist",
  data$liberal_level == "maximalist" & data$social_level == "social" & data$participatory_level == "participatory" ~ "Social-Participatory Maximalist",
  TRUE ~ "Others"
)

table(data$democracy_typology)

# Consolidated typology
data$Reduced_Typology <- case_when(
  data$democracy_typology == "Non-democrat" ~ "Non-democrats",
  data$democracy_typology %in% c("Minimalist", "Maximalist") ~ "Basic Liberal Democrats",
  data$democracy_typology %in% c("Social Minimalist", "Social Maximalist") ~ "Social-Oriented Democrats",
  data$democracy_typology %in% c("Participatory Minimalist", "Participatory Maximalist") ~ "Participatory-Oriented Democrats",
  data$democracy_typology %in% c("Social-Participatory Minimalist", "Social-Participatory Maximalist") ~ "Multidimensional Democrats",
  TRUE ~ "Others"
)

# Update final design
design <- svydesign(ids = ~1, weights = ~FATOR_POND, data = data)

# =============================================================================
# DEMOCRATIC COMPLEXITY MEASURE
# =============================================================================

# Calculate complexity with IRT weights
data <- data %>%
  mutate(
    raw_complexity = ifelse(basic_democrat == 1,
                            1 + 
                              2.401 * P14_dic + 1.646 * P12_dic + 1.522 * P11_dic +
                              1.885 * P08_dic + 1.825 * P06_dic + 2.352 * P07_dic +
                              1.783 * P03_dic + 1.689 * P09_dic + 2.191 * P04_dic +
                              1.763 * P05_dic + 1.853 * P13_dic + 1.433 * P19_dic, 0),
    
    Broad_Democratic_Complexity = (raw_complexity - min(raw_complexity, na.rm = TRUE)) / 
      (max(raw_complexity, na.rm = TRUE) - min(raw_complexity, na.rm = TRUE)) * 10,
    
    Restricted_Democratic_Complexity = ifelse(basic_democrat == 1, Broad_Democratic_Complexity, NA)
  )

# Update final design
design <- svydesign(ids = ~1, weights = ~FATOR_POND, data = data)

# =============================================================================
# WEIGHTED RESULTS AND VISUALIZATIONS
# =============================================================================

# Standard theme for graphs
standard_theme <- theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 11),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

# =============================================================================
# COMPARATIVE GRAPH: DEMOCRATS vs NON-DEMOCRATS (FIRST STAGE)
# =============================================================================

# Calculate weighted means for basic democrats vs non-democrats
mean_liberal_basic <- svyby(~liberal_democracy_scale, ~basic_democrat, design, svymean, na.rm = TRUE)
mean_social_basic <- svyby(~social_justice_scale, ~basic_democrat, design, svymean, na.rm = TRUE)
mean_participatory_basic <- svyby(~direct_democracy_scale, ~basic_democrat, design, svymean, na.rm = TRUE)

# Combine results
means_basic <- data.frame(
  Category = ifelse(mean_liberal_basic$basic_democrat == 1, "Democrats", "Non-democrats"),
  Liberal = round(mean_liberal_basic$liberal_democracy_scale, 3),
  Social = round(mean_social_basic$social_justice_scale, 3),
  Participatory = round(mean_participatory_basic$direct_democracy_scale, 3)
)

# Convert to long format
graph_data_basic <- pivot_longer(means_basic,
                                 cols = c(Liberal, Social, Participatory), 
                                 names_to = "Dimension", 
                                 values_to = "Mean")

# Define dimension order
graph_data_basic$Dimension <- factor(graph_data_basic$Dimension, 
                                     levels = c("Liberal", "Social", "Participatory"))

# Comparative graph of scales (first stage of typology)
basic_stage_graph <- ggplot(graph_data_basic, aes(x = Dimension, y = Mean, fill = Category)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7, color = "white") +
  scale_fill_manual(values = c("Democrats" = "#404040", "Non-democrats" = "#808080")) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  geom_text(aes(label = sprintf("%.3f", Mean)),
            position = position_dodge(width = 0.8), vjust = -0.5, size = 3) +
  labs(title = "",
       subtitle = "",
       x = "Dimensions of Democratic Conceptions",
       y = "Scale Mean (0-1)",
       fill = "") +
  standard_theme

print(basic_stage_graph)

# Weighted typology distribution
cat("\n=== DEMOCRATIC TYPOLOGY DISTRIBUTION (WEIGHTED) ===\n")
weighted_typ_table <- svytable(~Reduced_Typology, design)
weighted_typ_prop <- round(prop.table(weighted_typ_table) * 100, 1)
weighted_result <- data.frame(
  Type = names(weighted_typ_table),
  Weighted_N = round(as.numeric(weighted_typ_table), 0),
  Percentage = paste0(weighted_typ_prop, "%")
)
print(weighted_result[order(weighted_result$Weighted_N, decreasing = TRUE), ])

# Detailed typology distribution
cat("\n=== DETAILED TYPOLOGY DISTRIBUTION (WEIGHTED) ===\n")
weighted_detailed_table <- svytable(~democracy_typology, design)
weighted_detailed_prop <- round(prop.table(weighted_detailed_table) * 100, 1)
detailed_result <- data.frame(
  Type = names(weighted_detailed_table),
  Weighted_N = round(as.numeric(weighted_detailed_table), 0),
  Percentage = paste0(weighted_detailed_prop, "%")
)
print(detailed_result[order(detailed_result$Weighted_N, decreasing = TRUE), ])

# Weighted means by reduced typology
cat("\n=== WEIGHTED SCALE MEANS BY TYPOLOGY ===\n")

# Function to calculate weighted means by group
calculate_weighted_means <- function(variable, group) {
  filtered_design <- subset(design, !is.na(get(group)))
  result <- svyby(as.formula(paste("~", variable)), 
                  as.formula(paste("~", group)), 
                  filtered_design, svymean, na.rm = TRUE)
  return(result)
}

# Calculate means for each scale
mean_liberal <- calculate_weighted_means("liberal_democracy_scale", "Reduced_Typology")
mean_social <- calculate_weighted_means("social_justice_scale", "Reduced_Typology")
mean_participatory <- calculate_weighted_means("direct_democracy_scale", "Reduced_Typology")
mean_complexity <- calculate_weighted_means("Broad_Democratic_Complexity", "Reduced_Typology")

# Combine results
combined_means <- data.frame(
  Typology = mean_liberal$Reduced_Typology,
  Liberal = round(mean_liberal$liberal_democracy_scale, 3),
  Social = round(mean_social$social_justice_scale, 3),
  Participatory = round(mean_participatory$direct_democracy_scale, 3),
  Complexity = round(mean_complexity$Broad_Democratic_Complexity, 3)
)
print(combined_means)

