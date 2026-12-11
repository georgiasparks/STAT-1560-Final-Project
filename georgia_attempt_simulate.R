#' Simulate reviews for a new product launch
#' 
#' @param recommendations A data frame with one row per product, with columns detailing the number of product ratings, 
#' average rating, and traits listed. Output of product_recommeder. 
#' 
#' @param new_traits A character vector of the traits of the new product and a subset of trait_cols.
#' 
#' @param n_reviews The number of reviews to simulate
#' 
#' @return A tibble with one row per simulated review with columns review_id, rating, and one column for each attribute in profile.
#' 


simulate_product_launch <- function(recommendations, new_traits,  n_reviews = 100) {
  
  if (is.numeric(n_reviews)) {
    n_reviews <- as.integer(n_reviews)
  }
  
  if (!tibble::is_tibble(recommendations)) {
    stop("`product_traits` must be a tibble.")
  }
 
  if (!is.character(new_traits) || length(new_traits) == 0) {
    stop("`new_traits` must be a non-empty character vector.")
  }
  
  if(!is.integer(n_reviews) | n_reviews < 0 ) {
    stop("`n_reviews` must be a positive integer.")
  }
  

  
  #Reviews only for specific product type
 
  recommendations_wider <- recommendations %>%
    #Separating each trait from a single entry
    separate_longer_delim(
      cols = traits, 
      delim = ","
    ) %>%
    # Marking the traits as being present
    mutate( traits_present = 1) %>%
    #Making columns as binary variables
    pivot_wider( names_from = traits, values_from = traits_present, 
                values_fill = 0)
  
   
  
  # prepare past review data
  model_data <- recommendations_wider %>%
    select(-product_name, -n_reviews)
  
  # fit the linear model (rating against every other col)
  #Maybe add interaction terms?
  fit <- lm(avg_rating ~ ., data = model_data)
  
  # adding a row describing the new product and target consumer
  new_row <- tibble(.rows = 1)
  
  trait_cols <- setdiff(names(model_data), "avg_rating")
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
  
  
  
  return(simulated_reviews)
}

list <- simulate_product_launch(sample_primer, new_traits = c("fresh", "long-lasting"), n_reviews = 100)

