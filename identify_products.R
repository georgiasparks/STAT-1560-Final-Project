
#' Identify products based on targeted traits
#' 
#' @param products A data frame with one row per product. Must contain character
#' columns corresponding to each product's name, brand, product type, and 
#' description.
#' @param traits A character vector with the names of desired traits from the products
#' @param type A character vector with type of products to identify. 
#' @return A tibble with one row per product with character columns corresponding
#' to the product's name, traits, product type, and brand.
#' @examples
#'  example_products <- tibble::tibble(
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
#' identify_products(example_products, example_traits, type = NULL)
#'  path.R
         


identify_products <- function(products, traits, type = NULL) {
  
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
  
  
  #Making sure type is a character or null
  if (!is.null(type)) {
    if (!is.character(type) || length(type) == 0) {
      stop("`type` must either be NULL or a non-empty character vector.")
    }
    #Filtering products based on product type
    products <- products %>%
      filter(product_type %in% type)
  }
  
  
  
  #Non-NA traits in lower case
  traits <- str_to_lower(traits[!is.na(traits)])
  #Replacing hyphen with underscore to avoid hyphen issues
  traits <-  str_replace_all(traits,pattern = "-", replace = "_")
  
  #Filtering out NA and blank descriptions
  products <- products %>%
    filter(!is.na(description), str_trim(description) != "") %>%
    distinct(name, .keep_all = TRUE)
  
  
  
  #Replacing hyphen with underscore
  products$description <-  str_replace_all(products$description,
                                           pattern = "-", replace = "_")
  
  
  #Forming regex pattern
  pattern <- paste0("\\b(", str_c(str_escape(traits), collapse = "|"), ")\\b")
  #Extracting all of product descriptions and putting them as lower case
  matched <- str_extract_all(str_to_lower(products$description), pattern)
  
  product_traits <- products
  product_traits$traits <- NA_character_
  
  # Looping through matches
  for (i in seq_along(matched)) {
    #Finding unique matches
    unique_matches <- unique(matched[[i]])
    #If there exists a real match
    if (length(unique_matches) > 0) {
      #Identifying traits
      product_traits$traits[i] <- str_c(unique_matches, collapse = ", ")
    }
  }
  
  #Filtering out NAs
  product_traits <- product_traits %>%
    filter(!is.na(traits)) %>%
    #Deselect description
    select(-description)
 
  
  
  

  #Replacing underscores back with hyphens
  product_traits$traits <- str_replace_all(product_traits$traits, pattern = "_",
                                           replace = "-")
  
  
  
  return(product_traits)
}















