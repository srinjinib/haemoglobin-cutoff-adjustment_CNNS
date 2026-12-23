#Cleaning dataset
library(tidyverse)
library(haven)
library(ggplot2)
library(patchwork)
library(broom)
library(writexl)

setwd("D:/STUDENT/ISI_proj/Datasets")
df_raw04   <- read_dta("CNNS_04_version_1.0.dta")
nrow(df_raw04)
colnames(df_raw04)

# q102- gender variable: male 1 female 2
table(df_raw04$q102) 
table(df_raw04$q104y) 
#q103 dob

#reqd bms - fer_unic, rbcf_1unic, vtb12c_unic, hydrov_unic, vitaa_unic, zns_unic, uiod_unic
#uiod_unic - Urinary Iodine (not mentioned specifically, so dropped)
#crp1_dunic (data given but not included in word file desc)
# Cholesterol, HbA1c, Creatinine are NOT measured in 0-4 yrs

df_raw04 <- df_raw04[, c("caseid","q102","q104y","hgbn_alt_unic","crp1_dunic","fer_unic",
                         "vtb12c_unic","hydrov_unic","vitaa_unic","zns_unic","rbcf_1unic",
                         "uiod_unic" )]

nrow(df_raw04)
colnames(df_raw04)

class(df_raw04$hgbn_alt_unic)
attributes(df_raw04$hgbn_alt_unic)

# hgbn_alt_unic
table(
  factor(
    df_raw04$hgbn_alt_unic,
    levels = c(-99, 44444, 55555, 66666, 77777, 88888),
    labels = c(
      "Below the detectable value",
      "Quantity not sufficient",
      "Invalid result",
      "Not calculated",
      "Test not performed",
      "Sample not received"
    )
  ),
  useNA = "ifany"
)

#treat haemoglobin labelled values as missing
df_raw04 <- df_raw04 %>%
  mutate(
    hgbn_alt_unic = as.numeric(hgbn_alt_unic),
    hgbn_alt_unic = ifelse(
      hgbn_alt_unic %in% c(-99, 44444, 55555, 66666, 77777, 88888),
      NA,
      hgbn_alt_unic
    )
  )

class(df_raw04$hgbn_alt_unic)

class(df_raw04$crp1_dunic)
attributes(df_raw04$crp1_dunic)

# crp1_dunic
table(
  factor(
    df_raw04$crp1_dunic,
    levels = c(-98, -97, -96, -95, 44444, 55555, 66666, 77777, 88888),
    labels = c(
      "Less than 0.2",
      "Less than 3.1",
      "Less than 3.2",
      "Less than 3.3",
      "Quantity not sufficient",
      "Invalid result",
      "Not calculated",
      "Test not performed",
      "Sample not received"
    )
  ),
  useNA = "ifany"
)

#code crp less than values as character, rest as missing
df_raw04 <- df_raw04 %>%
  mutate(
    crp1_dunic = case_when(
      crp1_dunic == -98 ~ "Less than 0.2",
      crp1_dunic == -97 ~ "Less than 3.1",
      crp1_dunic == -96 ~ "Less than 3.2",
      crp1_dunic == -95 ~ "Less than 3.3",
      crp1_dunic %in% c(44444, 55555, 66666, 77777, 88888) ~ NA_character_,
      TRUE ~ as.character(crp1_dunic)
    )
  )

class(df_raw04$crp1_dunic)
unique(df_raw04$crp1_dunic[is.na(suppressWarnings(as.numeric(df_raw04$crp1_dunic)))])

class(df_raw04$fer_unic)
attributes(df_raw04$fer_unic)

# fer_unic
table(
  factor(
    df_raw04$fer_unic,
    levels = c(-99, 44444, 55555, 66666, 77777, 88888),
    labels = c(
      "Below the detectable value",
      "Quantity not sufficient",
      "Invalid result",
      "Not calculated",
      "Test not performed",
      "Sample not received"
    )
  ),
  useNA = "ifany"
)

# treat all special labels as missing and keep fer_unic numeric
df_raw04 <- df_raw04 %>%
  mutate(
    fer_unic = case_when(
      fer_unic %in% c(-99, 44444, 55555, 66666, 77777, 88888) ~ NA_real_,
      TRUE ~ as.numeric(fer_unic)
    )
  )

class(df_raw04$fer_unic)

class(df_raw04$vtb12c_unic)
attributes(df_raw04$vtb12c_unic)

# vtb12c_unic
table(
  factor(
    df_raw04$vtb12c_unic,
    levels = c(0, 1, 9999, 44444, 77777, 88888),
    labels = c(
      "Non-deficient",
      "Deficient",
      "Greater than 2000.0",
      "Quantity not sufficient",
      "Test not performed",
      "Sample not received"
    )
  ),
  useNA = "ifany"
)

# Non-deficient and Greater than 2000.0
# treat all other labelled categories as missing

df_raw04 <- df_raw04 %>%
  mutate(
    vtb12c_unic = case_when(
      vtb12c_unic == 0 ~ "Non-deficient",
      vtb12c_unic == 9999 ~ "Greater than 2000.0",
      vtb12c_unic %in% c(1, 44444, 55555, 66666, 77777, 88888) ~ NA_character_,
      TRUE ~ as.character(vtb12c_unic)
    )
  )

class(df_raw04$vtb12c_unic)
unique(df_raw04$vtb12c_unic[is.na(suppressWarnings(as.numeric(df_raw04$vtb12c_unic)))])


class(df_raw04$hydrov_unic)
attributes(df_raw04$hydrov_unic)

# hydrov_unic
table(
  factor(
    df_raw04$hydrov_unic,
    levels = c(-99, 0, 1, 44444, 55555, 66666, 77777, 88888),
    labels = c(
      "Less than 4.20",
      "Non-deficient",
      "Deficient",
      "Quantity not sufficient",
      "Invalid Result",
      "Not calculated",
      "Test not performed",
      "Sample not received"
    )
  ),
  useNA = "ifany"
)

# Less than 4.20
# treat all other labelled categories as missing

df_raw04 <- df_raw04 %>%
  mutate(
    hydrov_unic = case_when(
      hydrov_unic == -99 ~ "Less than 4.20",
      hydrov_unic %in% c(0, 1, 44444, 55555, 66666, 77777, 88888) ~ NA_character_,
      TRUE ~ as.character(hydrov_unic)
    )
  )

class(df_raw04$hydrov_unic)
unique(df_raw04$hydrov_unic[is.na(suppressWarnings(as.numeric(df_raw04$hydrov_unic)))])

class(df_raw04$vitaa_unic)
attributes(df_raw04$vitaa_unic)

# vitaa_unic
table(
  factor(
    df_raw04$vitaa_unic,
    levels = c(-98, -97, 0, 1, 9999, 44444, 77777, 88888),
    labels = c(
      "Less than 16.8",
      "Less than 7.1",
      "Non-deficient",
      "Deficient",
      "Greater than 205.1",
      "Quantity not sufficient",
      "Test not performed",
      "Sample not received"
    )
  ),
  useNA = "ifany"
)

# Keep only:
# "Less than 16.8"
# "Less than 7.1"
# "Greater than 205.1"

df_raw04 <- df_raw04 %>%
  mutate(
    vitaa_unic = case_when(
      vitaa_unic == -98 ~ "Less than 16.8",
      vitaa_unic == -97 ~ "Less than 7.1",
      vitaa_unic == 9999 ~ "Greater than 205.1",
      vitaa_unic %in% c(0, 1, 44444, 55555, 66666, 77777, 88888) ~ NA_character_,
      TRUE ~ as.character(vitaa_unic)
    )
  )

class(df_raw04$vitaa_unic)
unique(df_raw04$vitaa_unic[is.na(suppressWarnings(as.numeric(df_raw04$vitaa_unic)))])


class(df_raw04$rbcf_1unic)
attributes(df_raw04$rbcf_1unic)

# rbcf_1unic
table(
  factor(
    df_raw04$rbcf_1unic,
    levels = c(-99, 44444, 55555, 66666, 77777, 88888),
    labels = c(
      "Below the detectable value",
      "Quantity not sufficient",
      "Invalid result",
      "Not calculated",
      "Test not performed",
      "Sample not received"
    )
  ),
  useNA = "ifany"
)

df_raw04 <- df_raw04 %>%
  mutate(
    rbcf_1unic = case_when(
      rbcf_1unic == -99 ~ "Below the detectable value",
      rbcf_1unic == 77777 ~ "Test not performed",
      rbcf_1unic %in% c(44444, 55555, 66666, 88888) ~ NA_character_,
      TRUE ~ as.character(rbcf_1unic)
    )
  )

class(df_raw04$rbcf_1unic)
unique(df_raw04$rbcf_1unic[is.na(suppressWarnings(as.numeric(df_raw04$rbcf_1unic)))])

class(df_raw04$zns_unic)
attributes(df_raw04$zns_unic)

# zns_unic
table(
  factor(
    df_raw04$zns_unic,
    levels = c(-99, 44444, 55555, 66666, 77777, 88888),
    labels = c(
      "Below the detectable value",
      "Quantity not sufficient",
      "Invalid result",
      "Not calculated",
      "Test not performed",
      "Sample not received"
    )
  ),
  useNA = "ifany"
)

df_raw04 <- df_raw04 %>%
  mutate(
    zns_unic = case_when(
      zns_unic %in% c(-99, 44444, 55555, 66666, 77777, 88888) ~ NA_real_,
      TRUE ~ as.numeric(zns_unic)
    )
  )

class(df_raw04$zns_unic)

sum(is.na(df_raw04$hgbn_alt_unic))
sum(duplicated(df_raw04$caseid))
sum(!(abs(df_raw04$hgbn_alt_unic - mean(df_raw04$hgbn_alt_unic)) <= 5 * sd(df_raw04$hgbn_alt_unic)))

df <- df_raw04 %>%
  rename(
    hgb        = hgbn_alt_unic,
    ferritin   = fer_unic,       
    folate_raw = rbcf_1unic,     
    vitb12_raw = vtb12c_unic,    
    vita_raw   = vitaa_unic,     
    zinc       = zns_unic,       
    crp_raw    = crp1_dunic,
    vitd       = hydrov_unic,
    uiod       = uiod_unic,
    age        = q104y
  ) %>%
  mutate(
    sex_label = if_else(q102 == 1, "Male", "Female")
  )%>%
  # Remove missing/extreme haemoglobin values (beyond 5 SD)
  filter(!is.na(hgb)) %>%
  group_by(sex_label) %>%
  filter(abs(hgb - mean(hgb)) <= 5 * sd(hgb)) %>%
  ungroup()

#Remove duplicated case ids
df <- df %>%
  distinct(caseid, .keep_all = TRUE)

colnames(df)
nrow(df)
table(df$sex_label)

# biomarker variables
bm_vars <- c(
  "vitaa_unic",
  "vtb12c_unic",
  "rbcf_1unic",
  "zns_unic",
  "fer_unic",
  "crp1_dunic"
)

# frequency table of ONLY character categories
for (x in bm_vars) {
  
  cat("\n====================\n")
  cat("Variable:", x, "\n")
  cat("====================\n")
  
  # extract only non-numeric character values
  char_vals <- df_raw04[[x]][
    !is.na(df_raw04[[x]]) &
      is.na(suppressWarnings(as.numeric(df_raw04[[x]])))
  ]
  
  # print frequency table
  if (length(char_vals) > 0) {
    print(table(char_vals))
  } else {
    cat("No character values present\n")
  }
}

# ------------------------------------------------------------------------------
# 2. PARSE BIOMARKERS
# ------------------------------------------------------------------------------
classify_precise <- function(val, threshold) {
  ifelse(is.na(val), "missing",
         ifelse(val >= threshold, "precise_above", "precise_below"))
}

# 2a. Ferritin (threshold = 12 for agegroup 4)
df <- df %>%
  mutate(
    fer_threshold = 12,
    fer_val       = ferritin,
    fer_type      = classify_precise(fer_val, fer_threshold)
  )

# 2b. Folate
parse_folate <- function(raw_vec) {
  
  val  <- rep(NA_real_, length(raw_vec))
  type <- rep("missing", length(raw_vec))
  
  # Lowest observed numeric folate value
  numeric_vals <- suppressWarnings(as.numeric(raw_vec))
  lowest_folate <- min(numeric_vals, na.rm = TRUE)
  
  for (i in seq_along(raw_vec)) {
    
    x <- raw_vec[i]
    
    if (is.na(x) || tolower(x) == "test not performed") {
      
      type[i] <- "missing"
      val[i]  <- NA
      
    } else if (tolower(x) == "below the detectable value") {
      
      type[i] <- "range_below"
      val[i]  <- lowest_folate
      
    } else {
      
      n <- suppressWarnings(as.numeric(x))
      
      if (!is.na(n)) {
        
        val[i]  <- n
        type[i] <- if (n >= 151) {
          "precise_above"
        } else {
          "precise_below"
        }
        
      } else {
        
        type[i] <- "missing"
        val[i]  <- NA
      }
    }
  }
  
  list(val = val, type = type)
}
fol_p <- parse_folate(df$folate_raw)
df$fol_val  <- fol_p$val
df$fol_type <- fol_p$type

# 2c. Vitamin B12
parse_vitb12 <- function(raw_vec) {
  val  <- rep(NA_real_, length(raw_vec))
  type <- rep("missing", length(raw_vec))
  for (i in seq_along(raw_vec)) {
    x <- raw_vec[i]
    if (is.na(x)) {
      type[i] <- "missing"; val[i] <- NA
    } else if (grepl("^Greater than", x, ignore.case = TRUE)) {
      type[i] <- "range_above"; val[i] <- 2000
    } else if (tolower(x) == "non-deficient") {
      type[i] <- "range_above"; val[i] <- 203
    } else {
      n <- suppressWarnings(as.numeric(x))
      if (!is.na(n)) {
        val[i]  <- n
        type[i] <- if (n >= 203) "precise_above" else "precise_below"
      } else {
        type[i] <- "missing"; val[i] <- NA
      }
    }
  }
  list(val = val, type = type)
}
b12_p <- parse_vitb12(df$vitb12_raw)
df$b12_val  <- b12_p$val
df$b12_type <- b12_p$type

# 2d. Vitamin A
parse_vita <- function(raw_vec) {
  
  val  <- rep(NA_real_, length(raw_vec))
  type <- rep("missing", length(raw_vec))
  
  for (i in seq_along(raw_vec)) {
    
    x <- raw_vec[i]
    
    if (is.na(x)) {
      
      type[i] <- "missing"
      val[i]  <- NA
      
    } else if (grepl("^Less than", x, ignore.case = TRUE)) {
      
      bound <- suppressWarnings(
        as.numeric(gsub("[^0-9.]", "", x))
      )
      
      if (!is.na(bound)) {
        
        # Corrected replacements
        if (abs(bound - 7.1) < 1e-6) {
          val[i] <- 0
        } else if (abs(bound - 16.8) < 1e-6) {
          val[i] <- 7.1
        } else {
          val[i] <- bound
        }
        
        # Classification
        if (bound >= 20) {
          type[i] <- "range_contains"
        } else {
          type[i] <- "range_below"
        }
        
      } else {
        
        type[i] <- "missing"
        val[i]  <- NA
      }
      
    } else if (grepl("^Greater than", x, ignore.case = TRUE)) {
      
      bound <- suppressWarnings(
        as.numeric(gsub("[^0-9.]", "", x))
      )
      
      if (!is.na(bound)) {
        
        type[i] <- "range_above"
        val[i]  <- bound
        
      } else {
        
        type[i] <- "missing"
        val[i]  <- NA
      }
      
    } else {
      
      n <- suppressWarnings(as.numeric(x))
      
      if (!is.na(n)) {
        
        val[i]  <- n
        
        type[i] <- if (n >= 20) {
          "precise_above"
        } else {
          "precise_below"
        }
        
      } else {
        
        type[i] <- "missing"
        val[i]  <- NA
      }
    }
  }
  
  list(val = val, type = type)
}
va_p <- parse_vita(df$vita_raw)
df$va_val  <- va_p$val
df$va_type <- va_p$type

# 2e. Zinc (threshold = 65 for 0-4 yrs)
df <- df %>%
  mutate(
    zinc_threshold = 65,
    zn_val  = zinc,
    zn_type = classify_precise(zn_val, zinc_threshold)
  )

# 2f. CRP
parse_crp <- function(raw_vec) {
  val  <- rep(NA_real_, length(raw_vec))
  type <- rep("missing", length(raw_vec))
  for (i in seq_along(raw_vec)) {
    x <- raw_vec[i]
    if (is.na(x)) {
      type[i] <- "missing"; val[i] <- NA
    } else if (grepl("^Less than", x, ignore.case = TRUE)) {
      bound <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", x)))
      if (!is.na(bound)) {
        type[i] <- if (bound > 5) "range_contains" else "range_below"
        val[i]  <- bound
      } else {
        type[i] <- "missing"; val[i] <- NA
      }
    } else {
      n <- suppressWarnings(as.numeric(x))
      if (!is.na(n)) {
        val[i]  <- n
        type[i] <- if (n > 5) "precise_above" else "precise_below"
      } else {
        type[i] <- "missing"; val[i] <- NA
      }
    }
  }
  list(val = val, type = type)
}
crp_p <- parse_crp(df$crp_raw)
df$crp_val  <- crp_p$val
df$crp_type <- crp_p$type

# 2g. Vitamin D (deficiency cutoff = 12)

parse_vitd <- function(raw_vec) {
  
  val  <- rep(NA_real_, length(raw_vec))
  type <- rep("missing", length(raw_vec))
  
  for (i in seq_along(raw_vec)) {
    
    x <- raw_vec[i]
    
    if (is.na(x)) {
      
      type[i] <- "missing"
      val[i]  <- NA
      
    } else if (grepl("^Less than", x, ignore.case = TRUE)) {
      
      bound <- suppressWarnings(
        as.numeric(gsub("[^0-9.]", "", x))
      )
      
      if (!is.na(bound)) {
        
        val[i]  <- bound
        type[i] <- "range_below"
        
      } else {
        
        type[i] <- "missing"
        val[i]  <- NA
      }
      
    } else {
      
      n <- suppressWarnings(as.numeric(x))
      
      if (!is.na(n)) {
        
        val[i]  <- n
        type[i] <- if (n >= 12) {
          "precise_above"
        } else {
          "precise_below"
        }
        
      } else {
        
        type[i] <- "missing"
        val[i]  <- NA
      }
    }
  }
  
  list(val = val, type = type)
}

vitd_p <- parse_vitd(df$vitd)

df$vitd_val  <- vitd_p$val
df$vitd_type <- vitd_p$type


#Parsing complete
biomarker_types <- list(
  Ferritin = "fer_type", Folate = "fol_type", VitB12 = "b12_type",
  VitA = "va_type", VitD = "vitd_type", Zinc = "zn_type", CRP = "crp_type"
)
for (nm in names(biomarker_types)) {
  col <- biomarker_types[[nm]]
  cat(sprintf("  %-12s : %s\n", nm,
              paste(names(table(df[[col]])),
                    table(df[[col]]), sep = "=", collapse = " | ")))
}
