#Tests!


#Sample 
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



#Sample traits 
sample_traits <- c("lightweight", "hydrating", 
"dry", "sensitive", "matte", "smooth", "oily", "gentle", "fresh", "long-lasting")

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
notcharcol_products$product_name <- seq_len(nrow(noncharcol_products))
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






#Input checks for product_recommender

#Non data frame reviews
matrix_reviews<- matrix(sample_reviews)
expect_error(product_recommender(matrix_reviews, results))

#Non character traits
number_traits <- as.numeric(sample_traits)
expect_error(product_recommender(sample_reviews, results, number_traits))

#Missing valuable columns
results_missing <- results[,2:4]
expect_error(product_recommender(sample_reviews, results_missing))

#Non-numeric rating 
character_rating <- as.character(sample_reviews$rating)
expect_error(product_recommender(character_rating, sample_reviews))

#Non character category
expect_error(product_recommender(character_rating, sample_review, category = 14))
             
             
             


#Sample tests for product_recommender

#Sample to see product filtered on type
sample_primer <- product_recommender(sample_reviews, "Primer", results, reviewer_profile = NULL)

#Should get the Primer observations
expect_true(all(sample_primer$product_type == "Primer"))

#Sample using reviewer profile
sample_primer_prof <- product_recommender(sample_reviews, "Primer", results, 
                                   reviewer_profile = list(skin_type = "sensitive"))
#Should only be All-Day Prime (1 review)
expect_true(sample_primer_prof$product_name == "All-Day Prime")

#Sample using desired_traits
sample_primer_trait<- product_recommender(sample_reviews, "Primer", results, desired_traits = c("sensitive"))
#Should only be Grip-Filled Prime
expect_true(sample_primer_trait$product_name == "Grip-Filled Primer")

#Sample using reviewer profile and desired traits
sample_prof_trait<- product_recommender(sample_reviews, "Primer", results, desired_traits = c("long-lasting"),
reviewer_profile = list(eye_color = "blue"))
#Should only be Grip-Filled Primer
expect_true(sample_prof_trait$product_name == "Grip-Filled Primer" )



# Sample tests for optimize_product

# Non character trait_cols
number_trait_cols <- c(1, 2, 3)
expect_error(optimize_product(fit, number_trait_cols, subgroups))

# Non data frame subgroups
matrix_subgroups <- as.matrix(subgroups)
expect_error(optimize_product(fit, trait_cols, matrix_subgroups))

# Missing a trait the model uses
trait_cols_missing <- trait_cols[c(1, 3)]
expect_error(optimize_product(fit, trait_cols_missing, subgroups))

# Missing a needed subgroup column
subgroups_missing <- subgroups %>% select(skin_tone)
expect_error(optimize_product(fit, trait_cols, subgroups_missing))

# max_traits too small
expect_error(optimize_product(fit, trait_cols, subgroups, max_traits = 0))


