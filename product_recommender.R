#Take in reviews, the type of reviews, type, products and their  traits (output from identify_products), desired traits,  
#reviewer profile (like skin tone, skin type, hair color)

#' Recommends products based on reviewer profile
#' 
#' @param reviews A data frame with one row per review with character columns 
#' for product name brand, and product category, and reviewer attributes of skin_tone, 
#' skin_type, hair_color, and eye_color. A numeric column is present for product
#' rating.
#' 
#' @param type A string entry detailing the beauty product category
#' 
#' @param product_traits A tibble with one row per product with character columns corresponding
#' to the product's name, traits, product type, and brand.
#' 
#' @param desired_traits A character vector to further filter traits based on reviews. Defaults to NULL.
#' 
#' @param reviewer_profile A named list of optional reviewer attributes
#' (`skin_tone`, `skin_type`, `hair_color`, `eye_color`).  Defaults to NULL.
#' 
#' @return A tibble with one row per product with character column describing product name,
#' traits, type, and brand, with numeric columns for the number of reviews and average rating.
#' 
#' @examples
#' example_products <- tibble::tibble(
#'   name = c("Better Lipstick", "Best Lip Gloss", "Bestest Foundation"),
#'   brand = c("GlowCo", "ShineLab", "VelvetSkin"),
#'   product_type = c("Lipstick", "Lip Gloss", "Foundation"),
#'   description = c(
#'     "A hydrating, long-lasting lipstick with a smooth finish.",
#'     "Lightweight, non-sticky lip gloss for a fresh shine.",
#'     "Matte liquid foundation ideal for oily or sensitive skin."
#'   )
#' )
#'
#' example_traits <- c("hydrating", "long-lasting", "lightweight", "matte", "sensitive")
#'
#' example_product_traits <- identify_products(example_products, example_traits)
#'
#' example_reviews <- tibble::tibble(
#'   product_name = c("Better Lipstick", "Better Lipstick", "Best Lip Gloss", "Bestest Foundation"),
#'   product_type = c("Lipstick", "Lipstick", "Lip Gloss", "Foundation"),
#'   rating = c(5, 4, 4, 5),
#'   skin_tone = c("medium", "light", "medium", "deep"),
#'   skin_type = c("dry", "normal", "combination", "sensitive"),
#'   hair_color = c("brown", "blonde", "black", "brown"),
#'   eye_color = c("brown", "blue", "brown", "hazel")
#' )
#'
#' product_recommender(
#'   reviews = example_reviews,
#'   type = "Lipstick",
#'   product_traits = example_product_traits,
#'   desired_traits = c("hydrating"),
#'   reviewer_profile = list(skin_type = "dry")
#' )
#' 
#' 
#'



#Function recommending products
product_recommender <- function(reviews, type, product_traits, desired_traits = NULL,  
reviewer_profile = list(skin_tone = NULL, skin_type = NULL, 
                        hair_color = NULL, eye_color = NULL)) {
  
  
  #Testing that reviews is a dataframe
  if (!is.data.frame(reviews)) {
    stop("Reviews must be a dataframe.")
  }
  
  #Making sure product_traits is a tibble
  if (!is_tibble(product_traits)) {
    stop("`product_traits` must be a tibble.")
  }
  
  #Checking for desired traits being 
  if (!is.null(desired_traits) && !is.character(desired_traits)) {
    stop("`desired_traits` must be NULL or a character vector.")
  }
  
  
  #Identifying missing columns for product_traits
  product_traits_cols <- c("name", "traits", "product_type", "brand")
  missing_cols <- setdiff(product_traits_cols, names(product_traits))
  if (length(missing_cols) > 0) {
    stop("Missing necessary columns: ", paste(missing_cols, collapse = ", "))
    
  }
  
  #Identifying missing columns from reviews
  review_cols <- c("product_name", "product_type", "rating", "brand")
  missing_review_cols <- setdiff(review_cols, names(reviews))
  if (length(missing_review_cols) > 0) {
    stop("Missing necessary columns: ", paste(missing_review_cols, collapse = ", "))
    
  }
  
  #Checking if type is a string
  if (!is_string(type) | is.na(type)) {
    stop("`type` must be a single string.")
  }
  
  
  
  #Checking that reviewer_profile is a list
  if (!is.null(reviewer_profile) && !is.list(reviewer_profile) ) {
    stop("`reviewer_profile` must be a list.")
  }
  
  
  
  #Checking that each profile characeristic exists if not null and is a string
  profile_characteristics <- c("skin_tone", "skin_type", "hair_color", 
  "eye_color")
  
  #Looping through characteristics
  for (characteristic in profile_characteristics) {
    cur_characteristic <- reviewer_profile[[characteristic]]
    
    #Making sure characteristics are strings
    if (!is.null(cur_characteristic)) {
      if (!is_string(cur_characteristic)|| is.na(cur_characteristic)) {
        stop("`reviewer_profile$", characteristic, "` must be a single string.")
      }
    
    }
  }
  
  
  #Only getting products for our specific category
  typed_products <- product_traits %>%
    filter(product_type == type)
  
  #Keeping only  reviews for the product descriptions we have and adds 
  #traits we need
  
  
  #Also might need to modify depending on data
  filtered_reviews <- stringdist_inner_join(
    reviews, 
    typed_products,
    #joining by names
    by = c("product_name" = "name", "brand" = "brand"), 
    #we can change this depending on how far the distance is
    method = "jw",
    max_dist = 0.15                        
  ) 
    
  
  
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
    #Grouping products and their traits
    group_by(product_name, traits) %>%
    #Summarizing ratings
    summarise(
      avg_rating = mean(rating, na.rm = TRUE),
      n_reviews = n(),
      .groups = "drop"
    )
  
  
  
  if( !is.null(desired_traits) & length(desired_traits) > 0) {
    trait_vector <- unlist(desired_traits) %>% 
      str_to_lower() %>% 
      str_trim()
    
    
    #Protect against word boundaries
    trait_pattern <- paste0("\\b(", paste(trait_vector, collapse = "|"), ")\\b")
    
    recommendations <- recommendations %>%
      mutate(
        #Counting how many traits from the reviews match our desired traits
        trait_matches = str_count(traits, trait_pattern),
        #Scoring the matches
        score = (trait_matches * 2) + avg_rating
      ) %>%
      filter(trait_matches > 0) %>%
      #Arrange based on descending match score
      arrange(desc(score), desc(n_reviews))
  } else {
    recommendations <- recommendations %>%
      arrange(desc(avg_rating), desc(n_reviews))
  }
  
  
  return(recommendations)
}




