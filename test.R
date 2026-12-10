#Tests!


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

#Sample traits (capitalization for testing)
sample_traits <- c("lightweight", "hydrating", 
 "dry", "sensitive", "matte", "smooth", "oily", "gentle", "fresh")


#Sample results
results <- identify_products(sample_products, sample_traits)

print(results)


#Checking samples

#Checks for noncharacter traits
notcharacter_traits <- c(1:4)
expect_error(identify_prodducts(sample_products, notcharacter_traits))

#Checking against emptiness 
empty_traits <- c()
expect_error(identify_prodducts(sample_products, empty_traits))

#Checks for non data_frames
not_data_frame <- matrix(sample_products)
expect_error(identify_products(not_data_frame, sample_traits))

#Checking for missing columns
missing_brand <- sample_products
missing_brand$no_longer_brand <- missing_brand$brand
expect_error(identify_products(mssing_brand, sample_traits))


#Checking for product columns to be characters
notcharcol_products <- sample_products
notcharcol_products$product_name <- seq_len(nrow(nonchar_col_products))
expect_error(identify_products(notchar_col_products, sample_traits))


#Testing against capitalization in products
capitalized_sample <- sample_products
capitalized_sample$decription[1] <- str_to_upper(capitalized_sample$decription[1])
capitalized_products <- identify_products(capitalized_sample, sample_traits)
expect_equal(capitalized_products, results)

#Testing against capitalization in traits
capitalized_traits <- sample_traits
capitalized_traits[1] <- str_to_upper(capitalized_traits[1])
capitalized_product_traits <- identify_products(sample_products, capitalized_traits)
expect_equal(capitalized_product_traits, results)



