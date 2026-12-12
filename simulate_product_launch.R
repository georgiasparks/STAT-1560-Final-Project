#' Simulate reviews for a new product launch
#' 
#' @param reviews A data frame with one row per past review. Must contain a numeric rating column 1-5, one column for 
#' each reviewer attribute named in profile, and one 0/1 column for each trait in trait_cols.
#' @param trait_cols A character vector with the names of the trait columns in the reviews data frame.
#' @param new_traits A character vector of the traits of the new product and a subset of trait_cols.
#' @param profile A list describing the target consumer subgroup. Names are reviewer attribute columns in reviews; 
#' values are the groups such as a certain skin tone or skin type. 
#' @param n_reviews The number of reviews to simulate
#' 
#' @return A tibble with one row per simulated review with columns review_id, rating, and one column for each attribute in profile.
#' 
#' @example 
#' sim <- simulate_product_launch(
#'   reviews    = review_data,
#'   trait_cols = c("dewy", "matte", "long_lasting"),
#'   new_traits = c("dewy", "long_lasting"),
#'   profile    = list(skin_tone = "medium", skin_type = "dry"),
#'   n_reviews  = 500
#' ) 

simulate_product_launch <- function(reviews, trait_cols, new_traits, profile, n_reviews = 100) {
  
  # input checks
  if(!all(new_traits %in% trait_cols)) {
    stop("Some of these new traits are not in the review trait set")
  }
  profile_cols <- names(profile)
  
  # prepare past review data
  model_data <- reviews %>%
    select(rating, profile_cols, trait_cols) %>%
    na.omit()
  
  # fit the linear model (rating against every other col)
  #Maybe add interaction terms?
  fit <- lm(rating ~ ., data = model_data)
  
  # adding a row describing the new product and target consumer
  new_row <- as_tibble(profile)
  for(trait in trait_cols) {
    # for identification, assign 1 if the product has this trait
    new_row[[trait]] <- as.numeric(trait %in% new_traits)
  }
  
  # predict average rating for this product/consumer combo
  # and simulate reviews around this average
  predicted_mean <- predict(fit, newdata = new_row)
  sd <- sd(fit$residuals)
  
  simulated_reviews <- tibble(
    review_id = 1:n_reviews,
    rating = rnorm(n_reviews, mean = predicted_mean, sd = sd)
  ) %>%
    # whole numbers of 1-5 stars only
    mutate(rating = round(rating)) %>%
    mutate(rating = if_else(rating > 5, 5, rating)) %>%
    mutate(rating = if_else(rating < 1, 1, rating))
  
  for(col in profile_cols) {
    simulated_reviews[[col]] <- profile[[col]]
  }
  
  return(simulated_reviews)
}


 