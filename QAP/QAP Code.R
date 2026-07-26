# PREPARATION - Datasets and Libraries, include=FALSE, warning=FALSE
#Loading relevant packages
library(readxl)       # For reading Excel files
library(tidyr)        # For data tidying
library(plyr)         # For mapvalues function
library(dplyr)        # For data manipulation
library(stringr)      # For string manipulation
library(ggplot2)      # For data visualization
library(ggpattern)    # For patterned bar plots
library(gt)           # For creating tables
library(kableExtra)   # For creating tables
library(modelsummary) # For creating summary tables
library(igraph)       # For network analysis
library(tidygraph)    # For tidy graph manipulation
library(ggraph)       # For graph visualization
library(pdftools)     # For converting TikZ PDF to PNG

#Load datasets into R
#1. UCDP Dyadic Dataset
ucdp_dyadic <- read.csv("~/Studium/Dissertation/Dissertation Code/Datasets/ucdp-dyadic-181.csv")

#2. UCDP ESD Dataset
# Read the first sheet from the Excel file
ucdp_esd_ty <- read_excel("~/Studium/Dissertation/MSc Dissertation/MSc Dissertation Code/Datasets/ucdp-esd-ty-181.xlsx")

#3. UCDP GED Dataset
ucdp_ged <- read_excel("~/Studium/Dissertation/MSc Dissertation/MSc Dissertation Code/Datasets/GEDEvent_v25_1.xlsx")

#Checking for missing values
sum(is.na(ucdp_esd_ty)) #41179

# COMBINATION OF DATSETS #
# Add intensity, incompatibility and type to the dataset
ucdp_esd_ty <- ucdp_esd_ty %>%
  left_join(
    ucdp_dyadic %>%
      select(dyad_id, year, type, intensity),
    by = c("dyad_id", "year")
  )

# Confirm that the number of rows hasn't changed
nrow(ucdp_esd_ty) # correct: 10582 

# Add region to the dataset
# Restrict GED to the time range of the ESD dataset
ged_subset <- ucdp_ged %>%
  filter(year >= 1989 & year <= 2017)

# Create a dataset with unique dyad-year combinations and their corresponding regions
ged_region <- ged_subset %>%
  group_by(year, dyad_new_id) %>%
  summarise(
    region = paste(sort(unique(region)), collapse = "; "),
    .groups = "drop"
  )

# Merge region variable into ESD dataset
ucdp_esd_ty <- ucdp_esd_ty %>%
  left_join(
    ged_region,
    by = c("year" = "year",
           "dyad_id" = "dyad_new_id")
  )

# Ensure years before 1989 are NA
ucdp_esd_ty <- ucdp_esd_ty %>%
  mutate(region = ifelse(year < 1989, NA, region))
# Check the number of rows after merging (shouldn't have changed)
nrow(ucdp_esd_ty) # correct: 10582
# Sanity check
table(ucdp_esd_ty$region, useNA = "ifany")

# Remove unnecessary objects
rm(ucdp_dyadic, ucdp_ged, ged_subset, ged_region)
```

# DATA PREPARATION
# Removing observations with non-state supporters #
# Check the distribution of ext_nonstate
table(ucdp_esd_ty$ext_nonstate, useNA = "ifany") # 0 = state supporter = 8167, 1 = non-state supporter = 1149, NA = 1536
# Filter out non-state supporters
ucdp_esd_ty <- ucdp_esd_ty %>%
  filter(ext_nonstate == 0 | is.na(ext_nonstate))
# Check the number of rows after filtering
nrow(ucdp_esd_ty) # 9703 rows remaining -> correct


# Factorising relevant variables #
#ext_nonstate
ucdp_esd_ty$ext_nonstate <- factor(ucdp_esd_ty$ext_nonstate,
                                   levels = c(0, 1),
                                   labels = c("State Supporter", "Non-state Supporter"),
                                   exclude = NULL)
#ext_coalition
ucdp_esd_ty$ext_coalition <- factor(ucdp_esd_ty$ext_coalition,
                                    levels = c(0, 1),
                                    labels = c("Bilateral Support", "Coalition Support"),
                                    exclude = NULL)

#type of conflict - civil
ucdp_esd_ty$civil <- factor(ucdp_esd_ty$civil,
                            levels = c(0, 1),
                            labels = c("interstate", "intrastate"))

#type of conflict
ucdp_esd_ty$type <- factor(ucdp_esd_ty$type,
                           levels = c(1, 2, 3, 4),
                           labels = c("extrasystemic", "interstate", "intrastate", "internationalised intrastate"))

#Relevel type so that intrastate becomes the reference group in the regression analysis
ucdp_esd_ty$type <- factor(ucdp_esd_ty$type,
                           levels = c("intrastate", "extrasystemic", "interstate", "internationalised intrastate"))

#intensity
ucdp_esd_ty$intensity <- factor(ucdp_esd_ty$intensity,
                                levels = c(1, 2),
                                labels = c("Minor armed conflict", "War"))

# Creation of new variables #

# Creation of a variable indicating the number of different forms of support provided #
# Combining the separate forms of support variables into one
# categorical variable ranking different forms of support (from the lowest to the most extreme form of support/non-direct to direct support)
# Add a new column for the categorical variable
ucdp_esd_ty <- ucdp_esd_ty %>%
  mutate(
    ext_category = case_when(
      ext_sum == 0 ~ "no support",                                    # No support provided
      ext_sum > 1 ~ "several forms of support",                       # More than one type of support provided
      ext_u == 1 ~ "unknown support",                                 # Unknown support
      ext_o == 1 ~ "other support",                                   # Other support
      ext_l == 1 ~ "access to territory",                             # Access to territory
      ext_i == 1 ~ "intelligence",                                    # Intelligence
      ext_f == 1 ~ "funding",                                         # Funding
      ext_t == 1 ~ "training and expertise",                          # Training and expertise
      ext_m == 1 ~ "materiel and statistics",                         # Materiel and statistics
      ext_w == 1 ~ "weapons",                                         # Weapons
      ext_y == 1 ~ "access to infrastructure/joint operations",       # Access to infrastructure/joint operations
      ext_p == 1 ~ "foreign troop presence",                          # Foreign troop presence
      ext_x == 1 ~ "troop support",                                   # Troop support
      TRUE ~ "no support"                                             # Default to "no support"
    ),
    ext_category = factor(
      ext_category,
      levels = c(
        "no support",
        "unknown support",
        "other support",
        "access to territory",
        "intelligence",
        "funding",
        "training and expertise",
        "materiel and statistics",
        "weapons",
        "access to infrastructure/joint operations",
        "foreign troop presence",
        "troop support",
        "several forms of support"
      ),
    )
  )

# Creation of a variable to differentiate between indirect and direct support #
ucdp_esd_ty <- ucdp_esd_ty %>%
  mutate(
    ext_type = case_when(
      ext_sum == 0 ~ "no support",                               # No support provided
      ext_sum > 1 & (ext_x == 1 | ext_p == 1) &                  # Mixed direct and indirect
        (ext_l == 1 | ext_i == 1 | ext_f == 1 | 
           ext_t == 1 | ext_m == 1 | ext_w == 1 | ext_y == 1) ~ "direct and indirect",
      ext_sum > 1 & (ext_x + ext_p == ext_sum) ~ "direct",       # All support is direct
      ext_sum > 1 & (ext_l + ext_i + ext_f + ext_t + 
                       ext_m + ext_w + ext_y == ext_sum) ~ "indirect", # All support is indirect
      ext_x == 1 | ext_p == 1 ~ "direct",                        # Single direct support
      ext_l == 1 | ext_i == 1 | ext_f == 1 | ext_t == 1 | 
        ext_m == 1 | ext_w == 1 | ext_y == 1 ~ "indirect",       # Single indirect support
      ext_u == 1 ~ "unknown"                                     # Unknown support
    ),
    ext_type = factor(
      ext_type,
      levels = c("no support", "indirect", "direct", "direct and indirect", "unknown") # Set the order
    )
  )

# Creation of a variable indicating whether the observation is before or after 9/11 #
ucdp_esd_ty <- ucdp_esd_ty %>%
  mutate(
    nine_eleven = ifelse(year > 2001, "After 9/11", "Before 9/11")
  )

# Creation of a variable indicating whether the observation is during or after the Cold War #
ucdp_esd_ty <- ucdp_esd_ty %>%
  mutate(
    cold_war = case_when(
      year >= 1947 & year <= 1991 ~ "Cold War",
      year > 1991 ~ "Post-Cold War",
      TRUE ~ NA_character_ # Handles missing or out-of-range values
    )
  )

# Creation of a variable to indicate whether the observation is before, during, or after the Arab Spring #
ucdp_esd_ty <- ucdp_esd_ty %>%
  mutate(
    arab_spring = case_when(
      year >= 2010 & year <= 2012 ~ "During Arab Spring",
      year < 2010 ~ "Before Arab Spring",
      year > 2012 ~ "After Arab Spring",
      TRUE ~ NA_character_ # Handles missing or out-of-range values
    )
  )

# Ensure new variables are factors
ucdp_esd_ty$cold_war <- factor(ucdp_esd_ty$cold_war,
                               levels = c("Cold War", "Post-Cold War"))
ucdp_esd_ty$nine_eleven <- factor(ucdp_esd_ty$nine_eleven,
                                  levels = c("Before 9/11", "After 9/11"))
ucdp_esd_ty$arab_spring <- factor(ucdp_esd_ty$arab_spring,
                                  levels = c("Before Arab Spring", "During Arab Spring", "After Arab Spring"))

# Creation of a period variable
ucdp_esd_ty <- ucdp_esd_ty %>%
  mutate(
    period = case_when(
      cold_war == "Cold War" ~ "Cold War",
      cold_war == "Post-Cold War" & nine_eleven == "Before 9/11" ~ "Post-CW_Pre-9/11",
      nine_eleven == "After 9/11" & arab_spring == "Before Arab Spring" ~ "Post-9/11_Pre-ArabSpring",
      arab_spring == "During Arab Spring" ~ "Arab Spring",
      arab_spring == "After Arab Spring" ~ "Post-Arab Spring"
    )
  )
# Check distribution
table(ucdp_esd_ty$period)

# Alternative: Split dataset into subsets: During CW, Post CW + 9/11, After 9/11 + Before Arab Spring, After Arab Spring
# ucdp_CW <- ucdp_esd_ty %>% filter(cold_war == "Cold War")
# ucdp_postCW <- ucdp_esd_ty %>% filter(cold_war == "Post-Cold War")
# ucdp_CW911 <- ucdp_esd_ty %>% filter(cold_war == "Post-Cold War" & nine_eleven == "Before 9/11")
# ucdp_before911 <- ucdp_esd_ty %>% filter(nine_eleven == "Before 9/11")
# ucdp_911AS <- ucdp_esd_ty %>% filter(nine_eleven == "After 9/11" & arab_spring == "Before Arab Spring")
# ucdp_beforeas <- ucdp_esd_ty %>% filter(arab_spring == "Before Arab Spring")
# ucdp_dur-afteras <- ucdp_esd_ty %>% filter(arab_spring != "Before Arab Spring")
# ucdp_as <- ucdp_esd_ty %>% filter(arab_spring == "During Arab Spring")
# ucdp_postAS <- ucdp_esd_ty %>% filter(arab_spring == "After Arab Spring")

# Creation of a duration variable #
# Ensure the dataset is sorted by dyad_id and year
ucdp_esd_ty <- ucdp_esd_ty %>% arrange(dyad_id, year)
#Creation of a cumulative measure of duration
ucdp_esd_ty <- ucdp_esd_ty %>%
  group_by(dyad_id) %>%  # Group by dyad_id to calculate for each conflict-dyad
  mutate(
    start_year = min(year, na.rm = TRUE),  # Find the first year for each dyad_id
    cumulative_duration = year - start_year + 1  # Calculate duration as the difference from the start year
  ) %>%
  ungroup()  # Ungroup to return the dataset to its original structure
# Reorder columns to place the new ones after 'year'
ucdp_esd_ty <- ucdp_esd_ty %>%
  relocate(cumulative_duration, .after = year)

# Creation of common enemy variable
# Create dataset of who fights whom
conflict_pairs <- ucdp_esd_ty %>%
  select(actor_name, oppo_name, period) %>%
  distinct() %>%
  mutate(supporter_fights_same_enemy = 1)
# Check whether supporter is fighting the same opponent
ucdp_esd_ty <- ucdp_esd_ty %>%
  left_join(
    conflict_pairs, # Join with the conflict pairs dataset
    by = c(
      "ext_name" = "actor_name", # Join on supporter name matching actor_name in conflict_pairs
      "oppo_name", # Join on opponent name matching oppo_name in conflict_pairs
      "period" # Join on period to ensure we are comparing the same time frame
    )
  ) %>%
  mutate(
    common_enemy = ifelse(!is.na(supporter_fights_same_enemy), 1, 0) # Create common_enemy variable: 1 if supporter fights the same opponent, 0 otherwise
  ) %>%
  select(-supporter_fights_same_enemy) # Remove the intermediate variable used for the join
# Sanity check
table(ucdp_esd_ty$common_enemy)

# Creation of ext_region = region of the supporter
# List of supporting countries
unique(ucdp_esd_ty$ext_name)
# Create 'ext_region'
ucdp_esd_ty <- ucdp_esd_ty %>%
  mutate(ext_region = case_when(
    # Handle NAs
    is.na(ext_name) ~ NA_character_,
    # MIDDLE EAST
    str_detect(ext_name, "Iraq|Israel|Saudi Arabia|Yemen|Syria|Lebanon|Iran|Qatar|Jordan|United Arab Emirates|Emirati|Bahrain|Kuwait|Oman|Turkey|Cyprus") ~ "Middle East",
    # AFRICA
    str_detect(ext_name, "Libya|Egypt|Algeria|Sudan|Uganda|Angola|Morocco|Rwanda|Zambia|Zimbabwe|Rhodesia|Chad|Namibia|Burundi|Tanzania|DR Congo|Zaire|Niger|Cameroon|Benin|Ethiopia|South Africa|Eritrea|Central African Republic|Malawi|Mozambique|Botswana|Nigeria|Togo|Congo|Somalia|Kenya|Djibouti|Sierra Leone|Ghana|Ivory Coast|Guinea|Burkina Faso|Senegal|Gambia|Liberia|Mali|Tunisia|Mauritania|Madagascar") ~ "Africa",
    # AMERICAS
    str_detect(ext_name, "United States|USA|Argentina|Dominican Republic|Cuba|Brazil|Bolivia|Paraguay|Chile|Uruguay|Honduras|El Salvador|Nicaragua|Canada|Venezuela|Costa Rica|Panama|Colombia") ~ "Americas",
    # EUROPE
    str_detect(ext_name, "Russia|Soviet Union|United Kingdom|Netherlands|Spain|Portugal|Poland|Czech|Slovakia|Italy|Albania|Macedonia|Bulgaria|Moldova|Romania|Estonia|Latvia|Lithuania|Ukraine|Georgia|Azerbaijan|Norway|Denmark|Bosnia|Armenia|Hungary|Slovenia|Greece|Croatia|Belgium|France|Germany|Finland|Sweden|Ireland|Luxembourg|Austria|Iceland|Montenegro|Switzerland|Turkmenistan|Malta|Czechoslovakia|Yugoslavia|Serbia|Belarus") ~ "Europe",
    # ASIA (Includes Oceania/Pacific as per standard conflict region groupings)
    str_detect(ext_name, "China|Vietnam|North Korea|South Korea|Thailand|India|Pakistan|Nepal|Taiwan|Laos|Bangladesh|Myanmar|Burma|Kazakhstan|Mongolia|Philippines|Australia|Tonga|New Zealand|Singapore|Malaysia|Indonesia|Japan|Uzbekistan|Tajikistan|Kyrgyzstan|Bhutan|Solomon Islands|Micronesia|Marshall Islands|Palau|Cambodia|Kampuchea|Sri Lanka|Brunei|Afghanistan") ~ "Asia",
    # Catch-all for anything not matched
    TRUE ~ NA_character_
  ))
# Check for any names that ended up as NA in ext_region but have a name in ext_name
ucdp_esd_ty %>% 
  filter(!is.na(ext_name) & is.na(ext_region)) %>% 
  distinct(ext_name)

# Create proximity variable
ucdp_esd_ty <- ucdp_esd_ty %>%
  mutate(proximity = case_when(
    # If either variable is NA, result is NA
    is.na(ext_region) | is.na(region) ~ NA_real_,
    # 1 if the ext_region string is found within the region string
    # str_detect is case-sensitive by default, which matches your manual coding
    str_detect(region, fixed(ext_region)) ~ 1,
    # 0 otherwise
    TRUE ~ 0
  ))
# Check distribution of proximity variable
table(ucdp_esd_ty$proximity, useNA = "ifany")

# Clean dataset
ucdp_esd_ty <- ucdp_esd_ty %>%
  # Remove any observations with ext_sum == 0
  filter(ext_sum != 0) %>%
  # Select only the variables relevant for the analysis
  select(conflict_id, dyad_id, dyad_name, 
         year, cumulative_duration, period,
         actor_id, actor_name, actor_nonstate, 
         oppo_id, oppo_name, 
         civil, type, intensity, common_enemy,
         region, ext_region, proximity,
         ext_id, ext_name, ext_nonstate, ext_coalition, ext_coalition_name, ext_bothsides, ext_sup,
         ext_alleged, ext_sum, 
         ext_x, ext_p, ext_y, ext_w, ext_m, ext_t, ext_f, ext_i, ext_l, ext_o, ext_u,
         ext_type, ext_category)

# Layer and period aggregation
# Period #
table(ucdp_esd_ty$period)
# Create period_aggr
# aggregates post-9/11_pre-Arab Spring and Arab Spring into a single 9/11-AS period
ucdp_esd_ty <- ucdp_esd_ty %>%
  mutate(period_aggr = case_when(
    period %in% c("Post-9/11_Pre-ArabSpring", "Arab Spring") ~ "9/11-AS",
    TRUE ~ period
  ))

# create ext_aggr, aggregating direct support and operational support
ucdp_esd_ty <- ucdp_esd_ty %>%
  mutate(
    # Pre-compute group flags for clarity
    has_direct      = ext_x == 1 | ext_p == 1 | ext_y == 1,
    has_sim_ops     = ext_m == 1 | ext_w == 1 | ext_t == 1,
    has_ops         = ext_f == 1 | ext_i == 1 | ext_o == 1,
    has_territory   = ext_l == 1,
    has_unknown     = ext_u == 1,
    # Count distinct groups present
    n_groups        = as.integer(has_direct) + as.integer(has_sim_ops) +
      as.integer(has_ops)    + as.integer(has_territory)
  ) %>%
  mutate(
    ext_aggr = case_when(
      
      # Unknown only
      # Must come first: these have ext_sum == 1 and ext_u == 1, all others 0
      has_unknown & !has_direct & !has_sim_ops & 
        !has_ops & !has_territory                     ~ "Unknown support",
      # Mixed support
      # classify before single-type rules to avoid misclassification
      # Any combination involving direct support + anything else
      has_direct & (has_sim_ops | has_ops | has_territory) ~ "Mixed support",
      # Any combination involving territory + anything else
      has_territory & (has_sim_ops | has_ops)             ~ "Mixed support",
      # Any combination of similar operational + funding/intelligence/other
      has_sim_ops & has_ops                               ~ "Mixed support",
      
      # Single-group categories
      # Only reached if exactly one group is present
      has_direct    & !has_sim_ops & 
        !has_ops    & !has_territory                   ~ "Direct support",
      
      has_sim_ops   & !has_direct  & 
        !has_ops    & !has_territory                   ~ "Similar operational support",
      
      has_ops       & !has_direct  & 
        !has_sim_ops & !has_territory                  ~ "Operational support",
      
      has_territory & !has_direct  & 
        !has_sim_ops & !has_ops                        ~ "Access to territory",
      
      TRUE ~ NA_character_
    )
  )

# Verify the new distribution
cat("Distribution of ext_aggr:\n")
print(table(ucdp_esd_ty$ext_aggr, useNA = "always"))

# Check distributions of ext_aggr across period_aggr
table(ucdp_esd_ty$ext_aggr, ucdp_esd_ty$period_aggr)

# remove observations with Unknown support
ucdp_esd_ty <- ucdp_esd_ty %>%
  filter(ext_aggr != "Unknown support")

--------------------------------------------------------------------------------

# QAP ANALYSIS #
# broad
library(sna)
library(dplyr)
library(purrr)
library(tidyr)
library(knitr)
library(kableExtra)

# 1. Define categories
ext_aggr_types <- c(
  "Access to territory",
  "Direct support",
  "Mixed support",
  "Operational support",
  "Similar operational support"
)

periods <- c(
  "Cold War",
  "Post-CW_Pre-9/11",
  "9/11-AS",
  "Post-Arab Spring"
)

indep_vars <- c(
  "intensity",
  "type",
  "cumulative_duration",
  "common_enemy",
  "proximity"
)

# 2. Create binary response columns and recode intensity to binary
ucdp_esd_ty <- ucdp_esd_ty %>%
  mutate(
    resp_access_terr  = as.integer(ext_aggr == "Access to territory"),
    resp_direct       = as.integer(ext_aggr == "Direct support"),
    resp_mixed        = as.integer(ext_aggr == "Mixed support"),
    resp_operational  = as.integer(ext_aggr == "Operational support"),
    resp_sim_ops      = as.integer(ext_aggr == "Similar operational support"),
    intensity_bin     = as.integer(intensity == "War")
  )

response_col_map <- c(
  "Access to territory"          = "resp_access_terr",
  "Direct support"               = "resp_direct",
  "Mixed support"                = "resp_mixed",
  "Operational support"          = "resp_operational",
  "Similar operational support"  = "resp_sim_ops"
)

# 3. Create QAP output folder in working directory
save_dir <- file.path(getwd(), "QAP")
dir.create(save_dir, showWarnings = FALSE)

# Delete existing model .rds files before rerunning to avoid loading
# incorrectly fitted models from previous runs:
# file.remove(list.files(save_dir, pattern = "^model_.*\\.rds$", full.names = TRUE))

# 4. Matrix builder
build_matrix <- function(dyad_df, actors, value_col) {
  n   <- length(actors)
  mat <- matrix(0, nrow = n, ncol = n,
                dimnames = list(actors, actors))
  for (i in seq_len(nrow(dyad_df))) {
    from <- dyad_df$ext_name[i]
    to   <- dyad_df$actor_name[i]
    val  <- dyad_df[[value_col]][i]
    if (!is.na(from) && !is.na(to) &&
        from %in% actors && to %in% actors &&
        !is.na(val)) {
      mat[from, to] <- as.numeric(val)
    }
  }
  mat
}

# 5. QAP model function
# FIX: argument renamed from 'period' to 'period_label' to prevent
# any name conflict with dplyr/environment masking during subsetting
run_qap_model <- function(data, aggr_type, period_label, n_iter = 3500, iv = indep_vars) {
  
  # Use base R subsetting to avoid any dplyr scoping issues
  subset_data <- data[data$period_aggr == period_label, ]
  
  # Print row count to confirm subsetting is working correctly
  message("  Subsetting for period: '", period_label,
          "' — rows returned: ", nrow(subset_data),
          " (of ", nrow(data), " total)")
  
  if (nrow(subset_data) == 0) {
    message("No data for period: ", period_label)
    return(NULL)
  }
  
  resp_col <- response_col_map[aggr_type]
  
  # Use intensity_bin (binary 0/1) instead of intensity (string) in aggregation
  dyad_data <- subset_data %>%
    group_by(ext_name, actor_name) %>%
    summarise(
      response            = as.integer(any(.data[[resp_col]] == 1,  na.rm = TRUE)),
      intensity           = as.integer(any(intensity_bin == 1,      na.rm = TRUE)),
      type                = names(which.max(table(type))),
      cumulative_duration = mean(cumulative_duration,                na.rm = TRUE),
      common_enemy        = as.integer(any(common_enemy == 1,        na.rm = TRUE)),
      proximity           = as.integer(any(proximity == 1,           na.rm = TRUE)),
      .groups = "drop"
    ) %>%
    mutate(type = as.integer(as.factor(type))) %>%
    filter(!is.na(ext_name), !is.na(actor_name))
  
  if (nrow(dyad_data) == 0) {
    message("No valid dyads after removing NAs for: ", aggr_type, " | ", period_label)
    return(NULL)
  }
  
  actors <- unique(c(dyad_data$ext_name, dyad_data$actor_name))
  
  if (length(actors) < 3) {
    message("Too few actors for: ", aggr_type, " | ", period_label)
    return(NULL)
  }
  
  Y <- build_matrix(dyad_data, actors, "response")
  
  if (sum(Y, na.rm = TRUE) == 0) {
    message("Response matrix all zeros for: ", aggr_type, " | ", period_label)
    return(NULL)
  }
  
  X_list_full <- vector("list", length(iv))
  for (k in seq_along(iv)) {
    X_list_full[[k]] <- build_matrix(dyad_data, actors, iv[k])
  }
  names(X_list_full) <- iv
  
  has_variation <- sapply(X_list_full, function(mat) {
    length(unique(as.vector(mat))) > 1
  })
  
  dropped <- names(X_list_full)[!has_variation]
  if (length(dropped) > 0) {
    message("Dropping zero-variance predictors for ", aggr_type,
            " | ", period_label, ": ", paste(dropped, collapse = ", "))
  }
  
  X_list <- X_list_full[has_variation]
  
  if (length(X_list) == 0) {
    message("No valid predictors remain for: ", aggr_type, " | ", period_label)
    return(NULL)
  }
  
  model <- tryCatch({
    netlm(
      y              = Y,
      x              = X_list,
      mode           = "digraph",
      nullhyp        = "qap",
      test.statistic = "t-value",
      reps           = n_iter
    )
  }, error = function(e) {
    message("Model failed for: ", aggr_type, " | ", period_label, " — ", e$message)
    NULL
  })
  
  if (!is.null(model)) {
    model$dropped_vars  <- dropped
    model$included_vars <- names(X_list)
  }
  
  model
}

# 6. Extract results
extract_results <- function(model, aggr_type, period_label) {
  
  if (is.null(model)) return(NULL)
  
  included      <- if (!is.null(model$included_vars)) model$included_vars else indep_vars
  expected_vars <- c("Intercept", included)
  
  coef_vals    <- as.numeric(model$coefficients)
  tstat        <- as.numeric(model$tstat)
  p_tailed_low <- as.numeric(model$pleeq)
  p_tailed_hi  <- as.numeric(model$pgreq)
  
  n_coef_rows <- length(coef_vals)
  
  if (n_coef_rows != length(expected_vars)) {
    message("Row mismatch for ", aggr_type, " | ", period_label,
            ": expected ", length(expected_vars),
            ", got ", n_coef_rows, " — adjusting variable labels.")
    if (n_coef_rows < length(expected_vars)) {
      expected_vars <- expected_vars[seq_len(n_coef_rows)]
    } else {
      expected_vars <- c(expected_vars,
                         paste0("unknown_",
                                seq_len(n_coef_rows - length(expected_vars))))
    }
  }
  
  main_rows <- tibble(
    variable     = expected_vars,
    Coefficient  = coef_vals,
    t_value      = tstat,
    p_tailed_low = p_tailed_low,
    p_tailed_hi  = p_tailed_hi,
    ext_aggr     = aggr_type,
    period       = period_label,
    dropped      = FALSE
  )
  
  dropped_rows <- if (length(model$dropped_vars) > 0) {
    tibble(
      variable     = model$dropped_vars,
      Coefficient  = NA_real_,
      t_value      = NA_real_,
      p_tailed_low = NA_real_,
      p_tailed_hi  = NA_real_,
      ext_aggr     = aggr_type,
      period       = period_label,
      dropped      = TRUE
    )
  } else {
    NULL
  }
  
  bind_rows(main_rows, dropped_rows)
}

# 7. Unique file key builder
make_model_key <- function(aggr_type, period_label) {
  key <- paste(aggr_type, period_label, sep = "___")
  key <- gsub("[^A-Za-z0-9_]", "_", key)
  key
}

# 8. Run all models with skip-and-resume and incremental saving
models       <- list()
results_list <- list()

for (aggr_type in ext_aggr_types) {
  
  models[[aggr_type]] <- list()
  
  for (period in periods) {
    
    model_key  <- make_model_key(aggr_type, period)
    model_file <- file.path(save_dir, paste0("model_", model_key, ".rds"))
    
    if (file.exists(model_file)) {
      message("Loading existing model: ", aggr_type, " | ", period)
      model <- readRDS(model_file)
    } else {
      message("Running: ", aggr_type, " | ", period)
      model <- run_qap_model(ucdp_esd_ty, aggr_type,
                             period_label = period, n_iter = 3500)
      saveRDS(model, model_file)
      message("  Saved: ", model_file)
      Sys.sleep(30)
    }
    
    models[[aggr_type]][[period]] <- model
    
    result <- extract_results(model, aggr_type, period)
    if (!is.null(result)) {
      results_list[[paste(aggr_type, period, sep = " | ")]] <- result
    }
  }
  
  # Save rolling partial results after each category completes
  if (length(results_list) > 0) {
    partial_results_df <- bind_rows(results_list)
    saveRDS(partial_results_df,
            file.path(save_dir, "results_df_partial.rds"))
    write.csv(partial_results_df,
              file.path(save_dir, "results_df_partial.csv"),
              row.names = FALSE)
    message("Saved partial results after category: ", aggr_type)
  }
}

# 9. Save final complete objects
saveRDS(models,       file.path(save_dir, "models_all.rds"))
saveRDS(results_list, file.path(save_dir, "results_list_all.rds"))
message("Saved final models_all.rds and results_list_all.rds")

# 10. Compile final results_df
if (length(results_list) == 0) {
  
  message("No models returned results — check model fitting step.")
  
} else {
  
  results_df <- bind_rows(results_list) %>%
    filter(variable != "Intercept") %>%
    select(ext_aggr, period, variable, Coefficient,
           t_value, p_tailed_low, p_tailed_hi, dropped) %>%
    mutate(
      period   = factor(period,   levels = periods),
      variable = factor(variable, levels = indep_vars)
    ) %>%
    arrange(ext_aggr, period, variable)
  
  saveRDS(results_df, file.path(save_dir, "results_df_final.rds"))
  write.csv(results_df, file.path(save_dir, "results_df_final.csv"), row.names = FALSE)
  message("Saved results_df_final.rds and results_df_final.csv")
  
  # 11. Print one clean table per support type
  for (aggr_type in ext_aggr_types) {
    
    subset <- results_df %>%
      filter(ext_aggr == aggr_type)
    
    if (nrow(subset) == 0) {
      cat("\nNo results for:", aggr_type, "\n")
      next
    }
    
    table_data <- subset %>%
      mutate(
        Coefficient  = ifelse(dropped, NA, round(Coefficient,  3)),
        t_value      = ifelse(dropped, NA, round(t_value,      3)),
        p_tailed_low = ifelse(dropped, NA, round(p_tailed_low, 3)),
        p_tailed_hi  = ifelse(dropped, NA, round(p_tailed_hi,  3)),
        sig = case_when(
          dropped                                    ~ "dropped",
          p_tailed_low < 0.01 | p_tailed_hi < 0.01 ~ "***",
          p_tailed_low < 0.05 | p_tailed_hi < 0.05 ~ "**",
          p_tailed_low < 0.10 | p_tailed_hi < 0.10 ~ "*",
          TRUE                                       ~ ""
        )
      ) %>%
      select(
        Period      = period,
        Variable    = variable,
        Coefficient,
        `t-value`   = t_value,
        `p (left)`  = p_tailed_low,
        `p (right)` = p_tailed_hi,
        ` `         = sig
      )
    
    print(
      kbl(
        table_data,
        caption  = paste("QAP Regression Results —", aggr_type),
        booktabs = TRUE,
        align    = "llrrrrl",
        linesep  = ""
      ) %>%
        kable_styling(
          bootstrap_options = c("striped", "hover", "condensed"),
          latex_options     = c("hold_position", "scale_down"),
          full_width        = FALSE,
          font_size         = 11
        ) %>%
        column_spec(1, bold = TRUE) %>%
        row_spec(0,  bold = TRUE) %>%
        footnote(
          general = paste(
            "* p < 0.10, ** p < 0.05, *** p < 0.01.",
            "p (left) = proportion of permuted t-values <= observed;",
            "p (right) = proportion of permuted t-values >= observed.",
            "Significance flagged on the smaller of the two tails.",
            "'dropped' = zero-variance predictor excluded from model.",
            "Standard errors are not reported as netlm is permutation-based",
            "and does not produce SE estimates."
          ),
          general_title     = "Note:",
          footnote_as_chunk = TRUE
        )
    )
  }
}