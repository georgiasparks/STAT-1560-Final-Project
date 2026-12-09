
#' Identify products based on targeted traits
#' 
#' @param products A data frame with one row per product. Must contain character
#' columns corresponding to each product's name, brand, product type, and 
#' description.
#' @param traits A character vector with the names of desired traits from the products
#' @param model A udpipe_model that serves as a language pipeline for identifying
#' key traits
#' 
#' @return A tibble with one row per product with character columns corresponding
#' to the product's name, traits, product type, and brand. 
#' 
#' 
#' 
 #Downloading English language model
english_model <- udpipe_download_model(language = "english")


ud_model <- udpipe_load_model(english_model$file_model)

identify_products <- function(products, traits, model) {
  
  #Defining columns needed to determine identify the product
  product_cols <- c("name", "product_type","description", "brand")
  
  #Testing that products is a dataframe
  if (!is.data.frame(products)) {
    stop("Products must be a dataframe.")
  }
  
  #Protecting against missing columns
  missing_cols <- setdiff(product_cols, names(products))
  if (length(missing_cols) > 0) {
    stop("Missing necessary columns: ", paste(missing_cols, collapse = ", "))
    
  }
  
  #Determining which columns are character vectors
  character_cols <-  vapply(products[product_cols], is.character, 
  logical(1), USE.NAMES = TRUE)
  
  #Determining which columns are not character vectors
  noncharacter_cols <- product_cols[!character_cols]
  
  #Testing for noncharacter columns
  if(length(noncharacter_cols) > 0 ) {
    stop("Noncharacter column: ", paste(noncharacter_cols, collapse = ", "))
    
  }
  
  
  
  #Making sure traits are all characters
  if (!is.character(traits) || length(traits) == 0) {
    stop("`traits` must be a non-empty character vector")
  }
  
  #Checking model class
  if ( class(model) != "udpipe_model") {
    stop("`model` must be of class udpipe_model")
    
  }
  
  
  #Non-NA traits in lower case
  traits <- str_to_lower(traits[!is.na(traits)])
  #Replacing hyphen with underscore
  traits <-  str_replace_all(traits,pattern = "-", replace = "_")
  
  #Filtering out NA and blank descriptions
  products <- products %>%
    filter(!is.na(description), str_trim(description) != "")
  
  #Replacing hyphen with underscore
  products$description <-  str_replace_all(products$description,
                                           pattern = "-", replace = "_")
  
  clean_description <- products$description %>%
    #Makes string in lower case
    str_to_lower() 
   
  #Forming regex pattern
  pattern <- paste0("\\b(", str_c(str_escape(traits), collapse = "|"), ")\\b")
  matched <- str_extract_all(str_to_lower(products$description), pattern)
  
  product_traits <- products
  product_traits$traits <- NA_character_
  
  # 
  for (i in seq_along(matched)) {
    unique_matches <- unique(matched[[i]])
    if (length(unique_matches) > 0) {
      product_traits$traits[i] <- str_c(unique_matches, collapse = ", ")
    }
  }
  
  #
  product_traits <- product_traits %>%
    filter(!is.na(traits)) %>%
    select(-description)
  #Annotate products
  #annotated_products <- udpipe_annotate(model, x = clean_description, 
 # doc_id = products$name) %>%
    #Transform into tibble
   # as_tibble()
  
  
  
  #Maybe dont use udpipe and just do string matching with a pattern?
  #Avoids complication
  #Determining product traits
  #product_traits <- annotated_products %>%
    #Filtering based word being an adjective and in traits
   # mutate(matched_trait = case_when(
        #Finds if word in description exists in traits, turns into token
      #  token %in% traits ~ token,
        #Finds if the root word  exists in traits, turns into lemma
      #  lemma %in% traits ~ lemma,
    #  )
   # ) %>%
    #Making sure none are NA
   # filter(!is.na(matched_trait)) %>%
    #Just distinct product names and traits
   # distinct(doc_id, matched_trait) %>% 
    #Traits per product 
   # group_by(doc_id) %>%
   # summarise(
      #Making summary of product traits
     # traits = paste(matched_trait, collapse = ", "),
     # .groups = "drop"
   # ) %>%
   # rename(product_name = doc_id)
  
  
  
  
  
  #Adding product type
 # product_traits$product_type <- products$product_type[match(product_traits$product_name, 
#  products$name)]
  
  # Adding brand
  #product_traits$brand <- products$brand[match(product_traits$product_name, 
  #products$name)]
  
  product_traits$traits <- str_replace_all(product_traits$traits, pattern = "_",
                                           replace = "-")
  
  #Maybe add a section for multiword traits?
  
  #Or for grouping words together based on theme?
  

  
  return(product_traits)
}






#Sample 
sample_products <- tibble(
  name = c("HydraGlow Serum", "Pure Matte Foundation", "Charcoal Detox Mask", 
  "Daily Sun Shield"),
  brand = c("SuperSkin", "VelvetBeauty", "EarthPure", "SolCare"),
  product_type = c("Serum", "Foundation", "Mask", "Sunscreen"),
  description = c(
    "A lightweight, hydrating facial serum formulated for dry and sensitive skin. 
    Fragrance-free.",
    "Long-wearing liquid foundation with a smooth, matte finish. Ideal for oily skin.",
    "Deep-cleansing clay mask that leaves pores feeling fresh and clean without drying.",
    "Non-greasy, water-resistant mineral sunscreen that is gentle on sensitive skin."
  )
)

target_traits <- c("lightweight", "hydrating", 
"dry", "sensitive", "matte", "smooth", "oily", "gentle", "fresh", "NON-GREASY")


results <- identify_products(sample_products, target_traits, ud_model)
print(results)


#Checking samples

#Checks for noncharacter traits
notcharacter_traits <- c(1:4)
expect_error(identify_prodducts(sample_products, notcharacter_traits, ud_model))

#Checking against emptiness 
empty_traits <- c()
expect_error(identify_prodducts(sample_products, empty_traits, ud_model))

#Checks for non data_frames
not_data_frame <- matrix(sample_products)
expect_error(identify_products(not_data_frame, target_traits, ud_model))

#Checking for missing columns
missing_brand <- sample_products
missing_brand$no_longer_brand <- missing_brand$brand
expect_error(identify_products(mssing_brand, target_traits, ud_model))



#Checking for product columns to be characters
notcharcol_products <- sample_products
notcharcol_products$product_name <- seq_len(nrow(nonchar_col_products))
expect_error(identify_products(notchar_col_products, target_traits, ud_model))

first_pattern <- paste0( str_c(target_traits, collapse = "| "))
pattern <- paste0( str_c(unlist(matched[1]), collapse = ","))

matched<-str_match_all(sample_products$description, first_pattern)


sample_products$traits <- c()
for (i in  1:length(matched)) {
  #Matched traits
  matched_traits <- matched[i]
  
}

matched










