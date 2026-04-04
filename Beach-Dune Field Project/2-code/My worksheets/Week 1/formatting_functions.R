library(broom)
library(dplyr)

format_p <- function(p) {
  ifelse(
    is.na(p),
    NA_character_,
    ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
  )
}

# Format numeric values
format_num <- function(x, digits = 3) {
  ifelse(
    is.na(x),
    NA_character_,
    sprintf(paste0("%.", digits, "f"), x)
  )
}

# ANOVA table formatter
# Use with tidy(aov_model)
tidy_aov_table <- function(model) {
  tidy(model) %>%
    mutate(
      across(any_of(c("sumsq", "meansq")), ~ format_num(.x)),
      across(any_of(c("p.value")), ~ format_p(.x))
    )
}

# Regression table formatter
# Combines tidy() output with selected glance() statistics
tidy_lm_table <- function(model) {
  model_r2 <- glance(model)$r.squared
  model_p  <- glance(model)$p.value
  
  tidy(model) %>%
    mutate(
      across(any_of(c("estimate", "std.error")), ~ format_num(.x)),
      across(any_of(c("p.value")), ~ format_p(.x)),
      R2 = format_num(model_r2),
      Model_p = format_p(model_p)
    )
}