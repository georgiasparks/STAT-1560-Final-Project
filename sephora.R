#Sephora Data 

library(readr)
library(dplyr)
library(stringr)

#Reading products
products <-  read_csv("~/Desktop/output.csv")

#Sample reviews
reviews <- reviews_0_250 <- read_csv("~/Desktop/reviews_0-250.csv")

#Cleaning by removing unncessary columns
reviews <- reviews[, -1]

reviews$brand <- reviews$brand_name
reviews$product_type <- reviews$

#Long lasting products
long_lasting_products<- identify_products(products, "long-lasting")

recommendations_foundation<-product_recommender(reviews,
                      type = "foundation", long_lasting_products, reviewer_profile = list(skin_type = "oily"))





