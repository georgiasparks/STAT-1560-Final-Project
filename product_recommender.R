#Take in reviews, the type of reviews, product_category, products and their  traits (output from identify_products), desired traits,  reviewer profile (like skin tone, skin type, hair color)

#' Recommends products based on reviewer profile
#' 
#' @param reviews A data frame with one row per review
#' @param category A string entry detailing the beauty product category
#' @param product_traits A tibble with one row per product with character columns corresponding
#' to the product's name, traits, product type, and brand.
#' 
#' @return A tibble with one row per product with character column describing product name,
#' traits, type, and brand, with numeric columns for the number of reviews and average rating.
#' 
#' 
#'




product_recommender <- function(reviews, category, product_traits, 
    desired_traits = NULL,  
reviewer_profile = list(skin_tone = NULL, skin_type = NULL, 
                        hair_color = NULL, eye_color = NULL)) {
  
  #Only getting products for our specific category
  typed_products <- product_traits %>%
    filter(product_category == category)
  
  #Keeping only  reviews for the product descriptions we have and adds 
  #traits we need
  
  
  #Also might need to modify depending on data
  filtered_reviews <- stringdist_inner_join(
    reviews, 
    typed_products,
    #Add product names to
    by = c("product_name" = "product_name"), 
    #we can change this depending on how far the distance is
    method = "jw",
    max_dist = 0.15                        
  ) %>% 
    rename(product_name = product_name.y)
  
  
  #Filtering based on reviewer profile  
  if (!is.null(reviewer_profile$skin_tone)) {
    filtered_reviews <- filtered_reviews %>% 
      
      filter(skin_tone == reviewer_profile$skin_tone)
  }
  if (!is.null(reviewer_profile$skin_type)) {
    filtered_reviews <- filtered_reviews %>% 
      
      filter(skin_type == reviewer_profile$skin_type)
  }
  if (!is.null(reviewer_profile$hair_color)) {
    filtered_reviews <- filtered_reviews %>% 
      
      filter(hair_color == reviewer_profile$hair_color)
  }
  if (!is.null(reviewer_profile$eye_color)) {
    filtered_reviews <- filtered_reviews %>% 
      
      filter(eye_color == reviewer_profile$eye_color)
  }
  
  
  #Finding average rating based on traits
  recommendations <- filtered_reviews %>%
    group_by(product_name, traits) %>%
    summarise(
      avg_rating = mean(rating, na.rm = TRUE),
      n_reviews = n(),
      .groups = "drop"
    )
  
  
  
  if( !is.null(desired_traits) & length(desired_traits) > 0) {
    trait_vec <- unlist(desired_traits) %>% 
      str_to_lower() %>% 
      str_trim()
    
    
    #Protect against word boundaries
    
    trait_pattern <- paste0("\\b(", paste(trait_vec, collapse = "|"), ")\\b")
    
    recommendations <- recommendations %>%
      
      mutate(
        trait_matches = str_count(traits, trait_pattern),
        #Scoring the traits
        score = (trait_matches * 2) + avg_rating
      ) %>%
      filter(trait_matches > 0) %>%
      arrange(desc(score), desc(n_reviews))
  } else {
    recommendations <- recommendations %>%
      arrange(desc(avg_rating), desc(n_reviews))
  }
  
  
  
  
  return(recommendations)
}
