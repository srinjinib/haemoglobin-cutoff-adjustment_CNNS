setwd("D:/STUDENT/ISI_proj/subset_bm")
source("clean_59.R")
library(tidyverse)
library(broom)

SEX <- "Female"
d <- df %>% filter(sex_label == SEX, age >= 5, age <= 9)

# zinc: <65 ug/dL for under 10 years (no sex/fasting split)
d$zn_type <- ifelse(is.na(d$zn_val), "missing", ifelse(d$zn_val >= 65, "precise_above", "precise_below"))

# biomarkers with a healthy threshold (vitamin D excluded)
# sgn = expected sign of slope of Hb on biomarker: +1 if low is bad, -1 if high is bad
name <- c("Ferritin", "Folate", "VitB12", "VitA", "Zinc", "CRP", "Cholesterol", "HbA1c", "Creatinine")
val  <- c("fer_val", "fol_val", "b12_val", "va_val", "zn_val", "crp_val", "cho_val", "hba1c_val", "cr_val")
type <- c("fer_type", "fol_type", "b12_type", "va_type", "zn_type", "crp_type", "cho_type", "hba1c_type", "cr_type")
thr  <- c(15, 151, 203, 20, 65, 5, 200, 5.6, 0.7)
sgn  <- c(1, 1, 1, 1, 1, -1, -1, -1, -1)
g    <- list(log, log, log, log1p, identity, log, log, identity, log)   # transformations
bad  <- lapply(sgn, function(s) if (s > 0) c("precise_below", "range_below") else c("precise_above", "range_above"))
K <- length(name)

# ---- Step 1: count cases with >1 biomarker on the wrong side of threshold ----
wrong <- sapply(1:K, function(k) d[[type[k]]] %in% bad[[k]])
d$n_wrong <- rowSums(wrong)
cat(SEX, "- cases with >1 biomarker on wrong side:", sum(d$n_wrong > 1), "of", nrow(d), "\n")

# ---- Step 2: partition: regular / one group per wrong-side biomarker / multiple ----
d$group <- ifelse(d$n_wrong == 0, "regular",
                  ifelse(d$n_wrong == 1, name[max.col(wrong, ties.method = "first")], "multiple"))
print(table(d$group))

# ---- Steps 3 & 4: regress Hb on each biomarker (precise values only), then adjust Hb of its wrong-side group
#      using Table 1 imputation: LOW / HIGH scenario values.
#      adjusted Hb = Hb + slope * (g(HIGH) - g(LOW)); if slope has the wrong sign -> ignore biomarker (no correction)

# Table 1 imputation. med / p95 = age-group sample median / 95th percentile (precise values only)
impute_bm <- function(v, tp, med, p95, thr, sgn) {
  lo <- hi <- rep(NA_real_, length(v))
  if (sgn > 0) {                                   # Group A: above threshold is normal, beta > 0
    for (j in seq_along(v)) switch(tp[j],
                                   precise_above  = { lo[j] <- v[j]; hi[j] <- v[j] },
                                   precise_below  = { lo[j] <- v[j]; hi[j] <- med[j] },
                                   missing        = { lo[j] <- 0;    hi[j] <- med[j] },
                                   range_above    = { lo[j] <- v[j]; hi[j] <- v[j] },    # v = lower end of range
                                   range_below    = { lo[j] <- v[j]; hi[j] <- med[j] },  # v = lower end of range
                                   range_contains = { lo[j] <- 0;    hi[j] <- v[j] },    # v = upper end ("Less than X"), lower end = 0
                                   { lo[j] <- v[j]; hi[j] <- v[j] })
  } else {                                         # Group B: above threshold is abnormal, beta < 0
    for (j in seq_along(v)) switch(tp[j],
                                   precise_above  = { lo[j] <- v[j]; hi[j] <- med[j] },
                                   precise_below  = { lo[j] <- v[j]; hi[j] <- v[j] },
                                   missing        = { lo[j] <- max(p95[j], thr, na.rm = TRUE); hi[j] <- med[j] },
                                   range_above    = { lo[j] <- v[j]; hi[j] <- med[j] },  # v = upper end
                                   range_below    = { lo[j] <- v[j]; hi[j] <- v[j] },
                                   range_contains = { lo[j] <- v[j]; hi[j] <- med[j] },
                                   { lo[j] <- v[j]; hi[j] <- v[j] })
  }
  list(low = lo, high = hi)
}

d$hgb_adj <- d$hgb
for (k in 1:K) {
  x       <- g[[k]](d[[val[k]]])
  precise <- d[[type[k]]] %in% c("precise_above", "precise_below")
  use     <- d$group %in% c("regular", name[k]) & precise & is.finite(x)
  b       <- coef(lm(d$hgb[use] ~ x[use]))[2]
  ok      <- b * sgn[k] > 0
  cat(sprintf("%-12s slope = %7.4f (expected %s) -> %s\n", name[k], b, ifelse(sgn[k] > 0, "+", "-"),
              ifelse(ok, "adjusted", "no correction")))
  
  if (ok) {
    # age-group median and 95th percentile from precise observed values
    vp  <- ifelse(precise, d[[val[k]]], NA_real_)
    med <- ave(vp, d$age, FUN = function(z) median(z, na.rm = TRUE))
    p95 <- ave(vp, d$age, FUN = function(z) quantile(z, .95, na.rm = TRUE))
    
    idx <- which(d$group == name[k])
    imp <- impute_bm(d[[val[k]]][idx], d[[type[k]]][idx], med[idx], p95[idx], thr[k], sgn[k])
    
    # adjustment >= 0 by construction; guard against non-finite values (e.g. log of 0)
    adj <- b * (g[[k]](imp$high) - g[[k]](imp$low))
    adj <- ifelse(is.finite(adj), pmax(adj, 0), 0)
    d$hgb_adj[idx] <- d$hgb[idx] + adj
  }
}

# ---- Step 5: quantiles of normal Hb (regular + exactly-one-wrong cases, adjusted Hb) ----
sachdev <- 11.5    # WHO-based anaemia cutoff for 5-11 years (g/dL)

quant <- function(dat) {
  dat %>% group_by(age) %>%
    summarise(n = n(), p5 = quantile(hgb_adj, .05), p25 = quantile(hgb_adj, .25),
              p50 = quantile(hgb_adj, .50), p75 = quantile(hgb_adj, .75),
              p95 = quantile(hgb_adj, .95), .groups = "drop") %>%
    mutate(sachdev_cutoff = sachdev, p5_minus_cutoff = p5 - sachdev)
}

s5 <- d %>% filter(n_wrong <= 1)
print(quant(s5), n = Inf)

# ---- Step 6: same, restricted to cases with all biomarkers observed ----
s6 <- s5 %>% filter(if_all(all_of(type), ~ . != "missing"))
print(quant(s6), n = Inf)