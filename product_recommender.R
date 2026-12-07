#Idk if we should have this outside or inside function

#Downloading English language model
english_model <- udpipe_download_model(language = "english")

#Loading model for use
ud_model <- udpipe_load_model(english_model$file_model)



identify_products <- function(products, traits) {
  
  #Clean products outside of function (?) 
  
  clean_description <- products$description %>%
    #makes string in lower case
    str_to_lower() %>%
    #Replaces all hyphens with spaces
    str_replace_all("-", " ")
  
  
  #Annotate products
  annotated_products <- udpipe_annotate(ud_model, x = clean_description, 
                                        doc_id = products$name) %>%
    #Transform into tibble
    as_tibble()
  
  #Determining product traits
  product_traits <- annotated_products %>%
    #Filtering based solely on adjectives
    filter(lemma %in% traits) %>%
    distinct(doc_id, lemma) %>% 
    #Traits per product 
    group_by(doc_id) %>%
    summarise(
      traits = paste(lemma, collapse = ", "),
      .groups = "drop"
    ) %>%
    rename(product_name = doc_id)
  
  
  #Adding product type
  product_traits$product_type <- products$product_type[match(product_traits$product_name, products$name)]
  
  # Adding brand
  product_traits$brand <- products$brand[match(product_traits$product_name, products$name)]
  
  #Maybe add a section for multiword traits?
  
  return(product_traits)
}
