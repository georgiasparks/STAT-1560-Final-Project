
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

# Now, fitting a linear model to run the optimizer:

# lm w/ one "trait * skin_type" term per trait
fit <- lm(rating ~ skin_tone + skin_type +
            hydrating * skin_type +
            vegan * skin_type +
            cruelty_free * skin_type +
            plumping * skin_type +
            spf * skin_type,
          data = review_data)

subgroups <- unique(na.omit(review_data[, c("skin_tone", "skin_type")]))

best <- optimize_product(fit, trait_cols, subgroups,
                         objective = "worst_case", top_n = 5)

winner_traits    <- trait_cols[best[1, trait_cols] == 1]
runner_up_traits <- trait_cols[best[2, trait_cols] == 1]

# Running simulated reviews for the winning and second-place product configuration
skin_types <- unique(na.omit(review_data$skin_type))

sim_all <- tibble()
for (st in skin_types) {
  winner <- simulate_product_launch(review_data, trait_cols, winner_traits,
                                    list(skin_type = st), n_reviews = 500)
  winner$product <- "Optimal pick"
  
  runner_up <- simulate_product_launch(review_data, trait_cols, runner_up_traits,
                                       list(skin_type = st), n_reviews = 500)
  runner_up$product <- "Runner-up"
  
  no_traits <- simulate_product_launch(review_data, trait_cols, character(0),
                                       list(skin_type = st), n_reviews = 500)
  no_traits$product <- "No traits (baseline)"
  sim_all <- bind_rows(sim_all, winner, runner_up, no_traits)
}


# average simulated rating for each skin type and product
mean_ratings <- sim_all %>%
  group_by(skin_type, product) %>%
  summarize(mean_rating = mean(rating), .groups = "drop")

mean_ratings

#Creating a heatmap of optimizer results by skin type
top5 <- best[1:5, ]
top5$rank <- 1:5

heat_data <- cross_join(subgroups, top5)
heat_data$predicted <- predict(fit, newdata = heat_data)

# average over skin tones so there is one value per skin type and rank
heat_data <- heat_data %>%
  group_by(rank, skin_type) %>%
  summarise(predicted = mean(predicted), .groups = "drop")

ggplot(heat_data, aes(x = skin_type, y = factor(rank), fill = predicted)) +
  geom_tile() +
  geom_text(aes(label = round(predicted, 2))) +
  labs(title = "Predicted Rating of Top Trait Sets by Skin Type",
       x = "Skin type", y = "Rank (1 = optimal pick)", fill = "Predicted rating")

# Table with which traits each rank has
best[, c(trait_cols, "worst_case", "average")]

#Creating a stacked bar chart of simulated ratings for the optimal pick
winner_sims <- sim_all[sim_all$product == "Optimal pick", ]

ggplot(winner_sims, aes(x = skin_type, fill = factor(rating))) +
  geom_bar() +
  scale_fill_viridis_d(option = "mako", name = "Star rating") +
  labs(title = "Simulated Ratings for the Optimal Moisturizer",
       x = "Skin type", y = "Number of simulated reviews")

