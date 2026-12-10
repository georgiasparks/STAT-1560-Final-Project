optimize_product <- function(fit, trait_cols, subgroups, objective = "worst_case", max_traits = length(trait_cols), top_n = 5) {
  
  # tibble containing all possible trait combinations
  # 1 = has the trait, 0 = does not have the trait
  trait_combos <- tibble(start = 1)
  for (trait in trait_cols){
    without_trait <- trait_combos
    without_trait[trait] <- 0
    with_trait <- trait_combos
    with_trait[trait] <- 1
    trait_combos <- bind_rows(without_trait, with_trait)
  }
  trait_combos <- trait_combos %>%
    select(trait_combos, -start)
  
  # keep combinations with between one and maximum traits
  trait_combos$n_traits <- rowSums(trait_combos[trait_cols])
  trait_combos <- trait_combos %>%
    filter(n_traits >= 1, n_traits <= max_traits)
  
  # give each combo an id
  trait_combos$combo_id <- 1:nrow(trait_combos)
  
  # pair each trait w/ each consumer subgroup
  grid <- cross_join(subgroups, trait_combos)
  
  # predict each combination across all subgroups
  grid$predicted <- predict(fit, newdata = grid)
  scores <- grid %>%
    group_by(combo_id) %>%
    summarize(
      # subgroup w/ worst ratings
      worst_case = min(predicted),
      # typical subgroup
      average = mean(predicted)) %>%
    left_join(trait_combos, by = "combo_id")
  
  # rank by indicated objective & return best few options
  if (objective == "worst_case") {
    scores <- arrange(scores, desc(worst_case))
  } else {
    scores <- arrange(scores, desc(average))
  }
  
  return(head(scores, top_n))
  
}
