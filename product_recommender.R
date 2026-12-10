#Take in reviews, the type of reviews, type, products and their  traits (output from identify_products), desired traits,  reviewer profile (like skin tone, skin type, hair color)

#' Recommends products based on reviewer profile
#' 
#' @param reviews A data frame with one row per review with character columns 
#' for product name and product category, and reviewer attributes of skin_tone, 
#' skin_type, hair_color, and eye_color. A numeric column is present for product
#' rating.
#' @param type A string entry detailing the beauty product category
#' @param product_traits A tibble with one row per product with character columns corresponding
#' to the product's name, traits, product type, and brand.
#' @param desired_traits A character vector to further filter traits based on reviews
#' 
#' @return A tibble with one row per product with character column describing product name,
#' traits, type, and brand, with numeric columns for the number of reviews and average rating.
#' 
#' 
#'



#Maybe edit desired_traits? Unnecessary from the traits from product traits or not?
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
  review_cols <- c("product_name", "product_type", "rating")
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



#Sample tests

sample_products <- tibble(
  name = c("HydraGlow Serum", "Pure Matte Foundation", "Charcoal Detox Mask", 
           "Daily Sun Shield","Grip-Filled Primer","All-Day Prime"),
  brand = c("SuperSkin", "VelvetBeauty", "EarthPure", "SolCare","Lassié", "RealBrand"),
  product_type = c("Serum", "Foundation", "Mask", "Sunscreen", "Primer", "Primer"),
  description = c(
    "A lightweight, hydrating facial serum formulated for dry and sensitive skin. 
    Fragrance-free.",
    "Long-wearing liquid foundation with a smooth, matte finish. Ideal for oily skin.",
    "Deep-cleansing clay mask that leaves pores feeling fresh and clean without drying.",
    "Non-greasy, water-resistant mineral sunscreen that is gentle on sensitive skin.",
    "Lightweight, long-lasting primer to support sensitive skin",
    "Long-lasting primer to go all day. Perfect for keeping makeup fresh."
  )
)

target_traits <- c("lightweight", "hydrating", 
                   "dry", "sensitive", "matte", "smooth", "oily", "gentle", "fresh", "long-lasting")


results <- identify_products(sample_products, target_traits, ud_model)


sample_reviews <-tibble(product_name = c("HydraGlow Serum", "Pure Matte Foundation", "Charcoal Detox Mask", 
"Daily Sun Shield", "Grip-Filled Primer", "All-Day Prime","All-Day Prime" ),
brand = c("SuperSkin", "VelvetBeauty", "EarthPure", "SolCare", "Lassié", "RealBrand", "RealBrand"),
product_type = c("Serum", "Foundation", "Mask", "Sunscreen", "Primer", "Primer", "Primer"),
rating = c(5, 4, 2, 5, 4, 4, 5),
skin_tone = c("medium", "medium", NA, "medium", "deep", "light", NA ),
skin_type = c("dry", "dry", "oily", NA, NA, "sensitive", NA),
hair_color = c("brown", NA, NA, NA, "black", "black", "blonde"),
eye_color = c("brown", "brown", NA, NA, "blue", "brown", "brown")

)

#Sample to see product filtered on type
sample_rec1 <- product_recommender(sample_reviews, "Primer", results, reviewer_profile = NULL)

#Should get the Primer observations
print(sample_rec1)

#Sample using reviewer profile
sample_rec2 <- product_recommender(sample_reviews, "Primer", results, 
reviewer_profile = list(skin_type = "sensitive"))
#Should only be All-Day Prime (1 review)
print(sample_rec2)

#Sample using desired_traits
sample_rec3 <- product_recommender(sample_reviews, "Primer", results, desired_traits = c("sensitive"))
#Should only be Grip-Filled Prime
print(sample_rec3)

#Sample using reviewer profile and desired traits

sample_rec3 <- product_recommender(sample_reviews, "Primer", results, desired_traits = c("long-lasting"),
 reviewer_profile = list(eye_color = "blue"))
#Should only be Grip-Filled Primer
print(sample_rec3)


