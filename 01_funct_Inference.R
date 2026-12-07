# 01_funct_Inference.R
# Functions that turn published estimates + 95% CIs into our own inference.
# Method: each published CI is converted to a standard error on the log-odds
# (logit) scale: SE = (logit(upper) - logit(lower)) / (2 * 1.96).
# Two groups are compared with a z-test on the difference of log-odds.
# Requires tidyverse (see 00_requirements.R).

z975 <- qnorm(0.975)

# logit(): log-odds of a proportion p (0 < p < 1)
logit <- function(p) log(p / (1 - p))

# add_logit_scale()
# Input : data frame with percentage, ci_low, ci_high (all in percent)
# Output: same data plus p (proportion), logit_est and se_logit
add_logit_scale <- function(data) {
  data %>%
    mutate(p = percentage / 100,
           logit_est = logit(p),
           se_logit = (logit(ci_high / 100) - logit(ci_low / 100)) / (2 * z975))
}

# compare_sex()
# Female vs. male odds ratio, 95% CI, z-test, Holm-adjusted p-value for every
# age_group x outcome row.
# Input : data with age_group, outcome, sex (Male/Female), percentage, ci_low, ci_high
# Output: tibble with one row per age_group x outcome
compare_sex <- function(data) {
  data %>%
    add_logit_scale() %>%
    select(age_group, outcome, sex, percentage, logit_est, se_logit) %>%
    pivot_wider(names_from = sex, values_from = c(percentage, logit_est, se_logit)) %>%
    mutate(log_or = logit_est_Female - logit_est_Male,
           se = sqrt(se_logit_Female^2 + se_logit_Male^2),
           or = exp(log_or),
           or_low = exp(log_or - z975 * se),
           or_high = exp(log_or + z975 * se),
           z = log_or / se,
           p_value = 2 * pnorm(-abs(z)),
           p_holm = p.adjust(p_value, method = "holm"))
}

# interaction_test()
# Tests whether the female:male odds ratio differs between adolescents and
# adults (sex x age interaction on the log-odds scale), for each outcome.
# Input : output of compare_sex(). Output: tibble, one row per outcome.
interaction_test <- function(sex_tests) {
  sex_tests %>%
    mutate(age_key = ifelse(grepl("^Adol", age_group), "adol", "adult")) %>%
    select(outcome, age_key, log_or, se) %>%
    pivot_wider(names_from = age_key, values_from = c(log_or, se)) %>%
    mutate(log_ratio = log_or_adol - log_or_adult,
           se_ratio = sqrt(se_adol^2 + se_adult^2),
           ratio_of_or = exp(log_ratio),
           ratio_low = exp(log_ratio - z975 * se_ratio),
           ratio_high = exp(log_ratio + z975 * se_ratio),
           z = log_ratio / se_ratio,
           p_value = 2 * pnorm(-abs(z)),
           p_holm = p.adjust(p_value, method = "holm"))
}

# rounding_sensitivity()
# Published values are rounded to 0.1. This Monte Carlo check redraws every
# percentage and CI limit uniformly within +/- 0.05, recomputes the female:male
# odds ratio and z-statistic, and reports how stable the conclusions are.
# Input : data (as in compare_sex()), n_sim, seed
# Output: tibble with the 2.5%/97.5% quantiles of the OR, the smallest |z|
#         (2.5% quantile) and the share of simulations with |z| > 1.96
rounding_sensitivity <- function(data, n_sim = 10000, seed = 107) {
  set.seed(seed)
  draw <- function(row) {
    p <- runif(n_sim, row$percentage - 0.05, row$percentage + 0.05) / 100
    l <- runif(n_sim, row$ci_low - 0.05, row$ci_low + 0.05) / 100
    h <- runif(n_sim, row$ci_high - 0.05, row$ci_high + 0.05) / 100
    list(est = logit(p), se = (logit(h) - logit(l)) / (2 * z975))
  }
  keys <- data %>% distinct(age_group, outcome)
  out <- lapply(seq_len(nrow(keys)), function(i) {
    m <- data %>% filter(age_group == keys$age_group[i], outcome == keys$outcome[i], sex == "Male")
    f <- data %>% filter(age_group == keys$age_group[i], outcome == keys$outcome[i], sex == "Female")
    jm <- draw(m); jf <- draw(f)
    b <- jf$est - jm$est
    s <- sqrt(jf$se^2 + jm$se^2)
    tibble(age_group = as.character(keys$age_group[i]),
           outcome = as.character(keys$outcome[i]),
           or_q025 = unname(exp(quantile(b, 0.025))),
           or_q975 = unname(exp(quantile(b, 0.975))),
           min_abs_z = unname(quantile(abs(b / s), 0.025)),
           share_significant = mean(abs(b / s) > z975))
  })
  bind_rows(out)
}

# compare_to_cooccurring()
# Within females: odds of each suicidality outcome for co-occurring SUD+MDE
# versus SUD-only and versus MDE-only, with Holm-adjusted p-values.
# Input : data with age_group, status, outcome, percentage, ci_low, ci_high
compare_to_cooccurring <- function(data) {
  d <- add_logit_scale(data)
  co <- d %>%
    filter(status == "Co-occurring SUD and MDE") %>%
    select(age_group, outcome, pct_co = percentage, logit_co = logit_est, se_co = se_logit)
  other <- d %>%
    filter(status != "Co-occurring SUD and MDE") %>%
    select(age_group, outcome, status, pct_other = percentage,
           logit_other = logit_est, se_other = se_logit)
  inner_join(co, other, by = c("age_group", "outcome")) %>%
    mutate(log_or = logit_co - logit_other,
           se = sqrt(se_co^2 + se_other^2),
           or = exp(log_or),
           or_low = exp(log_or - z975 * se),
           or_high = exp(log_or + z975 * se),
           z = log_or / se,
           p_value = 2 * pnorm(-abs(z)),
           p_holm = p.adjust(p_value, method = "holm"))
}

# trend_test()
# Inverse-variance weighted regression of the log-odds on the ordered income
# category (fpl_order = 1..4), separately by age group. Variances are treated
# as known (from the CIs). Also returns a lack-of-linearity test (Q, df = n-2).
# Input : data with age_group, fpl_order, percentage, ci_low, ci_high
trend_test <- function(data) {
  data %>%
    add_logit_scale() %>%
    group_by(age_group) %>%
    group_modify(~ {
      X <- cbind(1, .x$fpl_order)
      w <- 1 / .x$se_logit^2
      V <- solve(t(X) %*% (w * X))
      beta <- V %*% t(X) %*% (w * .x$logit_est)
      b <- beta[2]
      se_b <- sqrt(V[2, 2])
      Q <- sum(w * (.x$logit_est - as.numeric(X %*% beta))^2)
      tibble(or_per_step = exp(b),
             or_low = exp(b - z975 * se_b),
             or_high = exp(b + z975 * se_b),
             z = b / se_b,
             p_value = 2 * pnorm(-abs(b / se_b)),
             Q = Q,
             p_nonlinear = pchisq(Q, df = nrow(.x) - 2, lower.tail = FALSE))
    }) %>%
    ungroup()
}

# comorbidity_metrics()
# Descriptive overlap measures by age group and sex (point estimates only;
# SUD and MDE are nested, so a CI would need the unpublished covariance).
#   p_mde_given_sud, p_sud_given_mde, and lift = P(both) / (P(SUD) * P(MDE)).
comorbidity_metrics <- function(sex_data) {
  sex_data %>%
    mutate(key = case_when(outcome == "SUD" ~ "sud",
                           outcome == "MDE" ~ "mde",
                           TRUE ~ "both")) %>%
    select(age_group, sex, key, percentage) %>%
    pivot_wider(names_from = key, values_from = percentage) %>%
    mutate(p_mde_given_sud = 100 * both / sud,
           p_sud_given_mde = 100 * both / mde,
           lift = (both / 100) / ((sud / 100) * (mde / 100)))
}

# implied_population()
# Data-validation check. number / percentage implies the size of the population
# the percentage is based on; for one age group and sex this should be the same
# for SUD, MDE and both, up to rounding (number to +/-0.5 thousand, percentage
# to +/-0.05). Returns the feasible range per outcome and whether the ranges
# for the three outcomes overlap.
implied_population <- function(sex_data) {
  sex_data %>%
    mutate(pop_low = (number_thousands - 0.5) / ((percentage + 0.05) / 100),
           pop_high = (number_thousands + 0.5) / ((percentage - 0.05) / 100)) %>%
    group_by(age_group, sex) %>%
    mutate(ranges_overlap = max(pop_low) <= min(pop_high),
           gap_pct = ifelse(ranges_overlap, 0, 100 * (max(pop_low) / min(pop_high) - 1))) %>%
    ungroup()
}
