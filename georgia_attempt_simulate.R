#' Simulate reviews for a new product launch
#' 
#' @param reviews A data frame with one row per past review. Must contain a numeric rating column 1-5, one column for 
#' each reviewer attribute named in profile, and one 0/1 column for each trait in trait_cols.
#' @param trait_cols A character vector with the names of the trait columns in the reviews data frame.
#' @param new_traits A character vector of the traits of the new product and a subset of trait_cols.
#' @param product_traits A tibble with one row per product with character columns corresponding
#' to the product's name, traits, product type, and brand.
#' @param profile A list describing the target consumer subgroup. Names are reviewer attribute columns in reviews; 
#' values are the groups such as a certain skin tone or skin type. 
#' @param n_reviews The number of reviews to simulate
#' 
#' @return A tibble with one row per simulated review with columns review_id, rating, and one column for each attribute in profile.
#' 


simulate_product_launch <- function(reviews, type, product_traits, new_traits, 
                                    reviewer_profile, n_reviews = 100) {
  
  if (!is.data.frame(reviews)) {
    stop("`reviews` must be a data frame.")
  }
  if (!tibble::is_tibble(product_traits)) {
    stop("`product_traits` must be a tibble.")
  }
  if (!is.character(type) || length(type) != 1 || is.na(type)) {
    stop("`type` must be a single string.")
  }
  if (!is.character(new_traits) || length(new_traits) == 0) {
    stop("`new_traits` must be a non-empty character vector.")
  }
  profile_cols <- names(reviewer_profile)
  
  #Reviews only for specific product type
  typed_reviews <- reviews %>%
    filter(product_type == type)
  
  #Products only of a specific type 
  typed_products <- product_traits %>%
    filter(product_type == type)
  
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


