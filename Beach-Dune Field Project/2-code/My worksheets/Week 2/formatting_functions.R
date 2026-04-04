library(broom)
library(dplyr)

# Format p-values values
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

# Regression table formatter
# Combines tidy() output with selected glance() statistics
tidy_lm_table <- function(model) {
  model_r2 <- glance(model)$r.squared
  model_p  <- glance(model)$p.value
  
  tidy(model) %>%
    mutate(
      across(any_of(c("estimate", "std.error", "statistic")), ~ format_num(.x)),
      across(any_of(c("p.value")), ~ format_p(.x)),
      R2 = format_num(model_r2),
      Model_p = format_p(model_p)
    )
}

# Regression table formatter
# Combines tidy() output with selected glance() statistics
posthoc_tidy_table <- function(x, model = NULL) {
  out <- x %>%
    select(-any_of(c("null.value", "df"))) %>%
    mutate(
      across(any_of(c("estimate", "std.error", "statistic")), ~ format_num(.x)),
      across(any_of(c("p.value", "adj.p.value")), ~ format_p(.x))
    )
  
  if (!is.null(model)) {
    model_r2 <- glance(model)$r.squared
    model_p  <- glance(model)$p.value
    
    out <- out %>%
      mutate(
        R2 = format_num(model_r2),
        Model_p = format_p(model_p)
      )
  }
  
  out
}