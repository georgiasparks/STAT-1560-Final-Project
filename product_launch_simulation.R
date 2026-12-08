#' Simulating product launch for a consumer subgroup
#' 
#' @param new_product_description A list containing words used in the new p
#' product description 
#' @param recommendations A dataframe with rated previous makeup products and 
#' their key terms (we can change the name when necessary).
#' 
#'
#'
#' @return A dataframe with every row corresponding to a simulated review to a 
#' product with that description.
#' 







product_launch_simulation <- function(new_product_description, 
recommendations, n_reviews ) { 
  
 #Weighted average rating for products based on that description 
  baseline_rating <- weighted.mean(recommendations$avg_rating, 
    recommendations$n_reviews, na.rm = TRUE)
  
  
  trait_impacts <- recommendations %>%
    #Making columns for each trait
   separate_rows(traits, sep = ",*") %>%
    filter(traits %in% new_product_description) %>%
    group_by(traits) %>%
    summarise(
      trait_avg = weighted.mean(avg_rating, n_reviews, na.rm = TRUE),
      impact      = trait_avg - baseline_rating,
      .groups   = "drop"
    )
  
  total_impact <- sum(trait_impacts$impact, na.rm = TRUE)
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  return(simulated_reviews)
  
}


