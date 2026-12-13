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
notcharcol_products$product_name <- seq_len(nrow(notcharcol_products))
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
expect_true(sample_primer_trait$name == "Grip-Filled Primer")

#Sample using reviewer profile and desired traits
sample_prof_trait<- product_recommender(sample_reviews, "Primer", results, desired_traits = c("long-lasting"),
reviewer_profile = list(eye_color = "blue"))
#Should only be Grip-Filled Primer
expect_true(sample_prof_trait$name == "Grip-Filled Primer" )


# Sample data for simulate_product_launch and optimize_product

n <- 1000

toy_reviews <- tibble(
  skin_tone  = sample(c("light", "medium", "deep"), n, replace = TRUE),
  skin_type = sample(c("dry", "oily", "combination"), n, replace = TRUE),
  dewy = rbinom(n, 1, 0.4),
  matte = rbinom(n, 1, 0.3),
  long_lasting = rbinom(n, 1, 0.5)
) %>%
  mutate(
    score = 3.5 + 0.5 * long_lasting + 0.3 * dewy - 0.2 * matte +
      if_else(dewy == 1 & skin_type == "dry", 0.5, 0) +
      if_else(matte == 1 & skin_type == "oily", 0.5, 0) +
      rnorm(n, mean = 0, sd = 0.8),
    rating = round(score),
    rating = if_else(rating > 5, 5, rating),
    rating = if_else(rating < 1, 1, rating)
  ) %>%
  select(-score)

toy_trait_cols <- c("dewy", "matte", "long_lasting")
toy_profile <- list(skin_tone = "medium", skin_type = "dry")

toy_fit <- lm(rating ~ dewy * skin_type + matte * skin_type +
                long_lasting + skin_tone, data = toy_reviews)

toy_subgroups <- unique(toy_reviews[, c("skin_tone", "skin_type")])


# Sample tests for simulate_product_launch

# New trait that is not in trait_cols
expect_error(simulate_product_launch(toy_reviews, toy_trait_cols,
                                     "brightening", toy_profile))

# Profile value that is not in the data
purple_profile <- list(skin_tone = "blue", skin_type = "dry")
expect_error(simulate_product_launch(toy_reviews, toy_trait_cols,
                                     "dewy", purple_profile))

# Output should have n_reviews rows, ratings from 1-5, and the profile values
sample_sim <- simulate_product_launch(toy_reviews, toy_trait_cols,
                                      c("dewy", "long_lasting"), toy_profile,
                                      n_reviews = 50)
expect_true(nrow(sample_sim) == 50)
expect_true(all(sample_sim$rating %in% 1:5))
expect_true(all(sample_sim$skin_type == "dry"))

# A product with long_lasting (built into the toy data as a plus)
# should average higher than one without it
with_longwear <- simulate_product_launch(toy_reviews, toy_trait_cols,
                                         "long_lasting", toy_profile,
                                         n_reviews = 2000)
without_longwear <- simulate_product_launch(toy_reviews, toy_trait_cols,
                                            "matte", toy_profile,
                                            n_reviews = 2000)
expect_true(mean(with_longwear$rating) > mean(without_longwear$rating))


# Sample tests for optimize_product

# max_traits too small
expect_error(optimize_product(toy_fit, toy_trait_cols, toy_subgroups,
                              max_traits = 0))

# Sample using max_traits
sample_one_trait <- optimize_product(toy_fit, toy_trait_cols, toy_subgroups,
                                     max_traits = 1)
# Should only be the 3 single-trait combinations
expect_true(all(sample_one_trait$n_traits == 1))
expect_true(nrow(sample_one_trait) == 3)

# Sample to see top_n limits the number of rows
sample_best <- optimize_product(toy_fit, toy_trait_cols, toy_subgroups,
                                top_n = 3)
expect_true(nrow(sample_best) == 3)

# Sample to check the toy data's strongest trait wins
# long_lasting helps every subgroup, so the top worst_case product should have it
expect_true(sample_best$long_lasting[1] == 1)