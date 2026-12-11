#Sephora Data 

library(readr)
library(dplyr)
library(stringr)
library(ggplot2)
#library(fmsb)

#Reading products
products <-  read_csv("~/Desktop/output.csv")

#Sample reviews
reviews_0_250 <- read_csv("~/Desktop/reviews_0-250.csv")
reviews_250_500 <- read_csv("~/Desktop/reviews_250-500.csv")
reviews_500_750 <- read_csv("~/Desktop/reviews_500-750.csv")
reviews_750_1250 <- read_csv("~/Desktop/reviews_750-1250.csv")
reviews_1250_end <- read_csv("~/Desktop/reviews_1250-end.csv")
product_info <- read_csv("product_info.csv")

#Combining reviews
reviews <- rbind(reviews_0_250, reviews_250_500, reviews_500_750,
                 reviews_750_1250, reviews_1250_end)


#Cleaning by removing unncessary columns
reviews <- reviews[, -1]


#Data cleaning!
product_info$description <- product_info$highlights
product_info$product_type <- product_info$tertiary_category
product_info$name <- product_info$product_name
product_info$brand <- product_info$brand_name
reviews$brand <- reviews$brand_name

#Skin types
skin_types <- c("oily", "dry", "combination", "normal")

#Vegan and cruelty free products
targeted_traits <- c("vegan","cruelty-free","hydrating")
 vegan_products<- identify_products(product_info, traits = targeted_traits)


#Vegan, cruelty-free, hydrating  moisturizers for dry skin
vegan_moisturizers_dry_skin<-product_recommender(reviews, type = "Moisturizers", 
 vegan_products, reviewer_profile = list(skin_type = "dry"))

vegan_moisturizers_oily_skin<-product_recommender(reviews, type = "Moisturizers", 
    vegan_products, reviewer_profile = list(skin_type = "oily"))

#Creating product vegan moisturizer recommendations for each skin type 
vegan_moisturizers <- list()
for (st in skin_types) {
  vegan_moisturizers[[st]] <- product_recommender(
    reviews,
    type = "Moisturizers",
    vegan_products,
    reviewer_profile = list(skin_type = st)
  ) %>%
    mutate(skin_type = st)
}

#Stacking dataframes on top of each other
 moisturizer_data <- bind_rows(vegan_moisturizers)
 
 #Separating traits 
 moisturizer_data <- moisturizer_data %>%
   separate_rows(traits, sep = ",") %>%
   group_by(skin_type, traits) %>%
   summarise(trait_score = weighted.mean(avg_rating, w = n_reviews, na.rm = TRUE), .groups = "drop") 
 
 





















