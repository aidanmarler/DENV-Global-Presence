### -- Models -- ###

# Dirichlet Multinomial

dirichletMultinomial <- list()
dirichletMultinomial$train <- function(d) {
  
  # 1. Get Proportional Spatial Presence
  d$p1 <- d$DEN1 / d$areas  # count / total areas that could report it as present
  d$p2 <- d$DEN2 / d$areas
  d$p3 <- d$DEN3 / d$areas
  d$p4 <- d$DEN4 / d$areas
  #   ... and log of total number of areas
  d$logN <- log(d$areas)
  
  # 2. Get cases we are regressing against
  train <- d[(d$case_1 + d$case_2 + d$case_3 + d$case_4) > 0, ]
  
  # 3. Construct matrix of serotyped case data
  Y <- as.matrix(train[, case_cols])
  
  # 4. Calculate Dirichlet-Multinomial (DM) Model
  DM <- MGLMreg(Y ~ p1 + p2 + p3 + p4 + logN, data = train, dist = "DM")
  
  return(DM)
}

dirichletMultinomial$predict <- function(d, DM) {
  
  # 1. Get Proportional Spatial Presence
  d$p1 <- d$DEN1 / d$areas  # count / total areas that could report it as present
  d$p2 <- d$DEN2 / d$areas
  d$p3 <- d$DEN3 / d$areas
  d$p4 <- d$DEN4 / d$areas
  #   ... and log of total number of areas
  d$logN <- log(d$areas)
  
  DM_cols <<- paste0("DM_", 1:4)
  
  # 5. Predict data with DM Model
  X <- model.matrix(~ p1 + p2 + p3 + p4 + logN, data = d)
  alpha <- exp(X %*% coef(DM))
  prop  <- alpha / rowSums(alpha)
  d[rownames(X), DM_cols] <- prop
  
  # 6. Calculate Simpson's Dominant Serotypes from DM modeled data
  d <- calcSimpsons(d, "DM", DM_cols)
  
  
  return(d)
}

# Fractional Logistic

fractionalLogistic <- list()

fractionalLogistic$train <- function(df) {
  FL_cols <<- paste0("FL_", 1:4)
  Y <- (df$case_D - 0.25) / 0.75
  FL <- glm(Y ~ area_D + log(areas), family = quasibinomial, data = df)
  return(FL)
}


fractionalLogistic$predict <- function(df, FL) {
  df$FL_D <- predict(FL, newdata = df, type = "response")
  df <- pullDominantFromD(df, "FL", area_cols, FL_cols)
  return(df)
}

### -- Validation -- ###

## Monte-Carlo Cross validation

fit_one <- function(split, model) {
  # Training Data
  train <<- analysis(split)
  if (model == "DM"){
    dirichletMultinomial(train) 
    fit <- DM 
  } else if (model =="FL"){
    fit <- fractionalLogistic$train(train) 
  }
  # Testing Data
  test  <<- assessment(split)
  
  # Predict test from training model
  pred <<- predict(fit, newdata = test, type = "response")
  p <- pmin(pmax(pred, 1e-6), 1 - 1e-6)
  
  tibble(
    rmse    = sqrt(mean((test$case_D - pred)^2)),
    mae     = mean(abs(test$case_D - pred)),
    rsq     = cor(test$case_D, pred)^2
  )
}


monteCarlo <- function(df, group, model, prop = 4/5, times = 1000){
  
  samples <- group_mc_cv(df, group = {{group}}, prop = prop, times = times)
  
  
  mc_df <- samples %>%
    mutate(metrics = purrr::map(splits, \(s) fit_one(s, model = model))) %>%
    tidyr::unnest(metrics)
  
  group_tracker <- mc_df 
  
  res <- list()
  
  res$mc <- mc_df
  
  # summary
  res$summary <- mc_df %>%
    summarise(across(c(rmse, mae, rsq), list(mean = mean, sd = sd))) %>%
    pivot_longer(
      everything(),
      names_to = c("metric", ".value"),
      names_sep = "_"
    ) %>%
    mutate(metric = toupper(metric))
  
  res$plots <- list()
  
  t <- "Fractional Log. MCCV - " 
  
  # plot the distribution of error across resamples
  res$plots$rmse_hist <- ggplot(mc_df, aes(rmse)) + geom_histogram(fill=cs$blue) + theme_clean +
    labs(
      title = paste0(t, "RMSE"),
      y="Frequency",
      x="Root Mean Sqare Error"
    )
  
  res$plots$mae_hist <- ggplot(mc_df, aes(mae)) + geom_histogram(fill=cs$blue) +  theme_clean +
    labs(
      title = paste0(t, "MAE"),
      y="Frequency",
      x="Mean Absolute Errorr"
    )
  
  res$plots$rsq_hist <- ggplot(mc_df, aes(rsq)) + geom_histogram(fill=cs$blue) + theme_clean +
    labs(
      title = paste0(t, "RSq"),
      y="Frequency",
      x="R-Squared"
    )
  
  
  return(res)
}