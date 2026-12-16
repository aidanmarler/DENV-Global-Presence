### -- Models -- ###

library(MGLM)

# Dirichlet Multinomial

dirichletMultinomial <- function(d) {
  
  DM_cols <<- paste0("DM_", 1:4)
  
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
  DM <<- MGLMreg(Y ~ p1 + p2 + p3 + p4 + logN, data = train, dist = "DM")
  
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
fractionalLogistic <- function(d) {
  FL_cols <<- paste0("FL_", 1:4)
  Y <- (d$case_D - 0.25) / 0.75
  
  FL <<- glm(Y ~ area_D + log(areas), family = quasibinomial, data = d)
  
  d$FL_D <- predict(FL, newdata = d, type = "response")
  
  paste0(d$FL_D)
  
  d <- pullDominantFromD(d, "FL", area_cols, FL_cols)
  
  return(d)
}

### -- Validation -- ###

## Monte-Carlo Cross validation

## An