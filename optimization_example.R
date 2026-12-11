
# Sample of optimizing/simulating ideal product launch: Moisturizers

# First finding the top traits tagged in product highlights for moisturizers...

# pulling only this type of product (can be repeated for another type)
type <- "Moisturizers" 
type_products <- product_info[product_info$product_type == type & !is.na(product_info$product_type), ]

# pulling out every quoted tag using '[^']+'
tags <- str_extract_all(type_products$description, "'[^']+'")

# flatten the list into one long vector and clean out NA
tags <- unlist(tags)
tags <- tags[!is.na(tags)]

# count how often each tag appears with the most common first
tag_counts <- sort(table(tags), decreasing = TRUE)
head(tag_counts, 50)

# creating vector of the top 5 single-word traits
traits <- c("hydrating", "vegan", "cruelty-free", "plumping", "spf")
product_traits <- identify_products(product_info, traits)


# getting info from review data for moisturizers
trait_cols <- str_replace_all(traits, "[- ]", "_")

review_data <- reviews %>%
  filter(product_type == type) %>%
  left_join(product_traits[, c("product_id", "traits")], by = "product_id")

# products with no traits should have NA; make that an empty string
review_data$traits[is.na(review_data$traits)] <- ""
for (i in 1:length(traits)) {
  review_data[trait_cols[i]] <- as.numeric(str_count(review_data$traits, traits[i]) > 0)
}