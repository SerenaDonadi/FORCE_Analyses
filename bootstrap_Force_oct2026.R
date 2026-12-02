# last update November 2026 (copy of bootstrap_Force_sept2026.R)
#
# Changes:
# 1) Lines 54-74: stale size_slopes block commented out (never used; the bootstrap makes its own).
# 2) Lines 119-128: size-trend bootstrap resamples years instead of fish, so fish from the same year stay together.
# 3) Lines 136-138 (Nov 2026): size-trend model uses day_of_month instead of yday_ct, to match the Fig. 1 models and the Methods.
#
# Manuscript:
# a) Methods: say years are resampled, and that size trends in the bootstrap use lm (no year random effect).
# b) Methods: reword the ACF/Breusch-Godfrey sentence; add ACF of year effects (autocorr-test.qmd) to SI.
# c) Update all bootstrap results after rerunning with nboot = 500.
library(lme4)
library(tidyr)
library(dplyr)
library(purrr)
library(ggbeeswarm)
library(readr)
library(broom.mixed)
library(lubridate)
library(stringr)
library(ggplot2)
theme_set(theme_light())

### Read data

# Read length-data 
d <- length_age12_stack_time_series7 |>
  mutate(
    year_ct = year - min(year),
    year_f = as.factor(year),
    yday = yday(dmy(catch_date)),
    yday_ct = yday - min(yday),
    # Make a new column called location to match stickleback data
    location = str_remove(sub.location_age, "_.*"),
    location_age_f = as.factor(sub.location_age)
  )

unique(d$location)
table(length_age12_stack_time_series7$location,length_age12_stack_time_series7$sub.location)
unique(filtered_stsp$sub.location)

stick <- filtered_stsp |>
  mutate(
    year_ct = year - min(year),
    year_f = as.factor(year),
    location = case_when(
      location == "Torhamn, Karlskrona Ö skärgård" ~ "Karlskrona Ö skärgård",
      location == "Askrikefjärden" ~ "Vaxholm",
      TRUE ~ location
    )
  ) |>
  drop_na(BIASmean)

# STALE (Oct 2026): not used, the bootstrap makes its own size_slopes
# First fit a model to get the main response (slope of length-at-age). Do this by location and age
# size_slopes <- d |>
#   group_by(location, age) |>
#   group_modify(~ {
#     m <- lmer(
#       total_length ~ year_ct + yday_ct + (1 | year_f),
#       data = .x,
#       REML = TRUE
#     )
#
#     tidy(m, effects = "fixed") |>
#       filter(term == "year_ct") |>
#       mutate(
#         size_slope = estimate,
#         size_slope_se = std.error,
#         .keep = "none"
#       )
#   }) |>
#   ungroup() |>
#   mutate(weights_sc = (1 / size_slope_se^2) / mean(1 / size_slope_se^2))

### Do the full bootstrap

# Prepare for the main boot strap by setting globally relevant ranges of predictor values
# for the conditional predictions, so that we use the same new_data in the prediction
# across all bootsrapts

temp_trends <- d |>
  distinct(location, year_ct, avg_temp_year) |> # removes duplicate rows, keeping only unique combinations of the variables. 
  group_by(location) |>
  group_modify(~ {
    m <- lm(avg_temp_year ~ year_ct, data = .x)
    tibble(temp_slope = coef(m)[["year_ct"]])
  }) |>
  ungroup()

stick_trends <- stick |>
  group_by(location) |>
  group_modify(~ {
    m <- lm(BIASmean ~ year_ct, data = .x)
    tibble(stick_slope = coef(m)[["year_ct"]])
  }) |>
  ungroup()

temp_grid_global <- seq(
  min(temp_trends$temp_slope, na.rm = TRUE),
  max(temp_trends$temp_slope, na.rm = TRUE),
  length.out = 60
)

stick_grid_global <- seq(
  min(stick_trends$stick_slope, na.rm = TRUE),
  max(stick_trends$stick_slope, na.rm = TRUE),
  length.out = 60
)

# Bootstrap! Approach is to fit models to the covariates on bootstrapped data, then n times,
# fit a model with the length trend as the response and the n_th covariate slope as the covariate


nboot <- 500 # Max did it 5000 in the last version, check
set.seed(123) # ensures you get the same “random” bootstrap each time 

boot_results <- map(seq_len(nboot), function(b) {
  # Bootstrap length trends (resample years within location-age groups)
  # CHANGED (Oct 2026): resample years (keeping all their fish) instead of individual fish
  size_slopes <- d |>
    group_by(location, age) |>
    group_modify(~ {
      yrs <- unique(.x$year)
      yrs_boot <- yrs[sample.int(length(yrs), replace = TRUE)]
      map_dfr(yrs_boot, \(y) filter(.x, year == y))
    }) |>
    ungroup() |>
    # END CHANGE
    group_by(location, age) |>
    group_modify(~ {
      # m <- lmer(
      #   total_length ~ year_ct + yday_ct + (1|year_f),
      #   data = .x,
      #   REML = TRUE
      # )
      # CHANGED (Nov 2026): day_of_month instead of yday_ct, to match the Fig. 1 models and the Methods
      m <- lm(
        total_length ~ year_ct + day_of_month, # SD: I think we may need a random factor year here? Test differences in the results. no convergence
        data = .x
      )
      tidy(m, effects = "fixed") |>
        filter(term == "year_ct") |>
        mutate(size_slope = estimate, size_slope_se = std.error, .keep = "none")
    }) |>
    ungroup() |>
    mutate(weights_sc = (1 / size_slope_se^2) / mean(1 / size_slope_se^2))
  
  # Bootstrap temperature trends
  temp_slopes <- d |>
    distinct(year_ct, avg_temp_year, location) |>
    group_by(location) |>
    slice_sample(prop = 1, replace = TRUE) |> # takes 100% of rows per group (same size as the original), with replacement.
    ungroup() |>
    group_by(location) |>
    group_modify(~ {
      m <- lm(avg_temp_year ~ year_ct, data = .x)
      tibble(temp_slope = coef(m)[["year_ct"]])
    }) |>
    ungroup()
  
  # Bootstrap stickleback trends
  stick_slopes <- stick |>
    group_by(location) |>
    slice_sample(prop = 1, replace = TRUE) |>
    ungroup() |>
    group_by(location) |>
    group_modify(~ {
      m <- lm(BIASmean ~ year_ct, data = .x)
      tibble(stick_slope = coef(m)[["year_ct"]])
    }) |>
    ungroup()
  
  # Join with length-trend data
  d2 <- size_slopes |>
    left_join(temp_slopes, by = "location") |>
    left_join(stick_slopes, by = "location")
  
  # Some models fail, especially as we increase the number of bootstrap replicates. This avoids breaking the entire loop
  m2 <- tryCatch(lmer(
    size_slope ~ temp_slope*age + stick_slope*age + (1|location),
    #size_slope ~ stick_slope*age + (1|location), # if I want to include temp and stsp in alternative models pga collinearity
    #size_slope ~ temp_slope*age + (1|location), # if I want to include temp and stsp in alternative models pga collinearity
    data = d2,
    weights = weights_sc 
  ),
  error = function(e) NULL
  )
  
  if (is.null(m2)) return(NULL)
  
  # Coefficients
  coef_tbl <- tidy(m2) |>
    dplyr::select(-effect, -group) |>
    # start R2
    bind_rows(
      tibble(
        term = c("R2m", "R2c"),
        estimate = as.numeric(MuMIn::r.squaredGLMM(m2))
      )
    ) |> 
    # end R2
    # filter(term %in% c("temp_slope", "stick_slope")) |>
    mutate(boot_id = b)
  
  # Coefficients
  #coef_tbl <- tidy(m2) |>
  #  dplyr::select(-effect, -group) |>
  #  # filter(term %in% c("temp_slope", "stick_slope")) |>
  #  mutate(boot_id = b)
  
  # Reference values when making the conditional predictions for the other variable
  temp_ref <- mean(d2$temp_slope, na.rm = TRUE)
  stick_ref <- mean(d2$stick_slope, na.rm = TRUE)
  
  # Temperature predictions
  pred_temp <- expand_grid(
    age         = c(2:5),
    boot_id     = b,
    variable    = "temperature",
    temp_slope  = temp_grid_global,
    stick_slope = stick_ref
  )
  
  pred_temp$pred_size_slope <- predict(m2, newdata = pred_temp, re.form = NA)
  
  # Stickleback prediction
  pred_stick <- expand_grid(
    age         = c(2:5),
    boot_id     = b,
    variable    = "stickleback",
    temp_slope  = temp_ref,
    stick_slope = stick_grid_global
  )
  
  pred_stick$pred_size_slope <- predict(m2, newdata = pred_stick, re.form = NA)
  
  # Bootstrap-level correlation between covariates
  cor_tbl <- tibble(
    boot_id = b,
    cor_temp_stick = cor(
      d2$temp_slope,
      d2$stick_slope,
      use = "complete.obs"
    )
  )
  
  list(
    coef = coef_tbl,
    pred = bind_rows(pred_temp, pred_stick),
    cor_covars = cor_tbl
  )
})


boot_results <- boot_results[!sapply(boot_results, is.null)]

# Collect bootstrap output
coef_boot <- map_dfr(boot_results, "coef")
pred_boot <- map_dfr(boot_results, "pred")
cor_boot <- map_dfr(boot_results, "cor_covars")

pred_boot <- pred_boot |>
  left_join(cor_boot, by = "boot_id")

### Summarise and plot output

# Summarize output
coef_summary <- coef_boot |>
  summarise(
    median = median(estimate),
    lwr_95 = quantile(estimate, 0.025),
    upr_95 = quantile(estimate, 0.975),
    .by = term
  )

pred_summary_stick <- pred_boot |>
  # filter(between(cor_temp_stick, -0.5, 0.5)) |>
  filter(variable == "stickleback") |>
  summarise(
    est = mean(pred_size_slope),
    lwr = quantile(pred_size_slope, 0.1),
    upr = quantile(pred_size_slope, 0.9),
    .by = c(stick_slope, variable, age)
  )

pred_summary_temp <- pred_boot |>
  # filter(between(cor_temp_stick, -0.5, 0.5)) |>
  filter(variable == "temperature") |>
  summarise(
    est = mean(pred_size_slope),
    lwr = quantile(pred_size_slope, 0.1),
    upr = quantile(pred_size_slope, 0.9),
    .by = c(temp_slope, variable, age)
  )

pred_summary <- bind_rows(
  pred_summary_temp |>
    rename(x = temp_slope),
  pred_summary_stick |>
    rename(x = stick_slope)
)

# Plot
# coefficient distributions
coef_summary <- coef_boot |> 
  summarise(
    prop_positive = mean(estimate > 0),
    max_est = max(estimate),
    min_est = min(estimate),
    median_est = median(estimate),
    mean_est = mean(estimate),
    .by = term
  ) |> 
  mutate(
    label = round(prop_positive, 2),
    y_pos = max_est + 0.05 * (max_est - min_est)
  ) |> 
  filter(!grepl("sd", term))

# export table with summary of bootstrapped estimates
library(openxlsx)
write.xlsx(coef_summary, file="C:/RprojectsSerena/FORCE_Analyses/coef_summary.xlsx",
           sheetName = "", colNames = TRUE, rowNames = TRUE, append = F)

coef_boot |> 
  filter(!grepl("sd", term)) |> 
  ggplot(aes(term, estimate)) +
  facet_wrap(~term, scales = "free") +
  geom_quasirandom(data = coef_boot |> 
                     filter(!grepl("sd", term)) |> 
                     group_by(term) |> 
                     slice_sample(n = 200),
                   alpha = 0.1) +
  geom_hline(yintercept = 0, alpha = 0.5, linetype = 2) +
  geom_boxplot(width = 0.1, alpha = 0.5, fill = NA, size = 1, outliers = FALSE) +
  theme(axis.text.x = element_blank(),
        axis.title.x = element_blank()) +
  labs(y = "Estimate") +
  geom_text(
    data = coef_summary,
    aes(x = term, y = y_pos, label = label),
    hjust = -0.5, vjust = 1,
    inherit.aes = FALSE,
    size = 3
  )

# Covariate correlation
ggplot(cor_boot, aes(x = cor_temp_stick)) +
  geom_histogram(bins = 30) +
  coord_cartesian(expand = 0) +
  labs(x = "Correlation(temp slope, stick slope)")

summary(cor_boot$cor_temp_stick)
summary(abs(cor_boot$cor_temp_stick))

# Conditional predictions
pred_summary |>
  ggplot(aes(x = x, y = est, color = factor(age), fill = factor(age))) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.2, color = NA) +
  geom_line() +
  #facet_grid(variable~age) +
  facet_wrap(~variable, scales = "free_x") +
  labs(x = "Covariate trend", y = "Predicted size trend") +
  scale_color_manual(values = c("orange","green", "red", "blue" )) + # change colors here
  scale_fill_manual(values = c("orange","green", "red", "blue")) + # change colors here
  theme_minimal() +
  theme(
    legend.position = "right",
    text = element_text(size = 13)
  )

dev.off()
tiff(filename = "C:/RprojectsSerena/FORCE_Analyses/Fig.tiff",
     units="in", width=5, height=4.5, res=600)
