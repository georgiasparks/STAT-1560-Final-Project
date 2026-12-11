#Sephora Data 

library(readr)
library(dplyr)
library(stringr)

#Reading products
products <-  read_csv("~/Desktop/output.csv")

#Sample reviews
reviews_0_250 <- read_csv("~/Desktop/reviews_0-250.csv")
reviews_250_500 <- read_csv("~/Desktop/reviews_250-500.csv")
reviews_500_750 <- read_csv("~/Desktop/reviews_500-750.csv")
reviews_750_1250 <- read_csv("~/Desktop/reviews_750-1250.csv")
reviews_1250_end <- read_csv("~/Desktop/reviews_1250-end.csv")

#Combining reviews
reviews <- rbind(reviews_0_250, reviews_250_500, reviews_500_750,
                 reviews_750_1250, reviews_1250_end)


#Cleaning by removing unncessary columns
reviews <- reviews[, -1]


product_info <- read_csv("product_info.csv")

product_info$description <- product_info$highlights
product_info$product_type <- product_info$tertiary_category
product_info$name <- product_info$product_name
product_info$brand <- product_info$brand_name

#Vegan and cruelty free products
 vegan_products<- identify_products(product_info, traits = c("vegan","cruelty-free" ))

reviews$brand <- reviews$brand_name


#Vegan moisturizers for dry skin
vegan_moisturizers_dry_skin<-product_recommender(reviews, type = "Moisturizers", 
 vegan_products, reviewer_profile = list(skin_type = "dry"))

opti




