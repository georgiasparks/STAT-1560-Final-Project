#Idk if we should have this outside or inside function



#' Identify products based on desired traits
#' 
#' @param products A data frame with one row per product. Must contain character
#' columns corresponding to each product's name, brand, product type, and 
#' description.
#' @param traits A character vector with the names of desired traits from the products
#' 
#' @return A tibble with one row per product with character columns corresponding
#' to the product's name, traits, product type, and brand. 
#' 
#' 
#' 
 #Downloading English language model
english_model <- udpipe_download_model(language = "english")


ud_model <- udpipe_load_model(english_model$file_model)

identify_products <- function(products, traits) {
  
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
  
  
  #Non-NA traits in lower case
  traits <- str_to_lower(traits[!is.na(traits)])
  
  clean_description <- products$description %>%
    #Makes string in lower case
    str_to_lower() 
  
  
  #Annotate products
  annotated_products <- udpipe_annotate(ud_model, x = clean_description, 
  doc_id = products$name) %>%
    #Transform into tibble
    as_tibble()
  
  #Determining product traits
  product_traits <- annotated_products %>%
    #Filtering based word being an adjective and in traits
    filter(upos == "ADJ", lemma %in% traits) %>%
    distinct(doc_id, lemma) %>% 
    #Traits per product 
    group_by(doc_id) %>%
    summarise(
      traits = paste(lemma, collapse = ", "),
      .groups = "drop"
    ) %>%
    rename(product_name = doc_id)
  
  
  #Adding product type
  product_traits$product_type <- products$product_type[match(product_traits$product_name, 
  products$name)]
  
  # Adding brand
  product_traits$brand <- products$brand[match(product_traits$product_name, 
  products$name)]
  
  #Maybe add a section for multiword traits?
  
  #Or for grouping words together based on theme?
  
  return(product_traits)
}



#Sample tests
sample_products <- tibble(
  name = c("HydraGlow Serum", "Pure Matte Foundation", "Charcoal Detox Mask", "Daily Sun Shield"),
  brand = c("SuperSkin", "VelvetBeauty", "EarthPure", "SolCare"),
  product_type = c("Serum", "Foundation", "Mask", "Sunscreen"),
  description = c(
    "A lightweight, hydrating facial serum formulated for dry and sensitive skin. Fragrance-free.",
    "Long-wearing liquid foundation with a smooth, matte finish. Ideal for oily skin.",
    "Deep-cleansing clay mask that leaves pores feeling fresh and clean without drying.",
    "Non-greasy, water-resistant mineral sunscreen that is gentle on sensitive skin."
  )
)

target_traits <- c("lightweight", "hydrating", 
"dry", "sensitive", "matte", "smooth", "oily", "gentle", "fresh")


results <- identify_products(sample_products, target_traits)
print(results)

