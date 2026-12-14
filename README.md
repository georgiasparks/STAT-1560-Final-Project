# README

### Background

Within the crowded scene of cosmetics, marketing is heavily reliant upon the support of product descriptors to inform consumers of the product experience. These descriptions are frequently clouded by buzzwords and trending terms, forcing consumer expectations to be slightly uncertain, especially across specific consumer profiles. 

### Summary & Purpose

This repository serves as a market research tool to analyze web-based beauty product catalogs and consumer reviews to simulate beauty product performance across various profiles and determine optimal term combinations. This project aims to answer the following practical foundational questions:

1.  Which specific product descriptive terms drive higher ratings across distinct consumer profiles?

2.  How is the approval for a new hypothetical product by a consumer profile given its known product traits expected to be distributed?

3.  Which combinations of descriptive for a product maximizes and minimizes performance across consumer subgroups?

### Design

#### Collaboration

This repository was jointly designed and created by Aura Machanic and Georgia Sparks. Of the four functions created, two were placed into the hands of each contributor. Georgia managed the functions tasked with analyzing current products, while Aura created the functions for testing future products.

#### Data

To utilize this tool, two compatible datasets are required to provide the necessary product and review information. The product dataset should contain known product names, type, brand, and description, while reviews should refer to the same product by its name and product type. Reviews must contain numeric ratings, and have potential reviewer attributes such as skin tone, skin type, hair color, and eye color to analyze as a subgroup.

For our analysis, product catalogs and product reviews were sourced from [Kaggle](https://www.kaggle.com/datasets/nadyinky/sephora-products-and-skincare-reviews). It details information from Sephora's catalog, scraped in March 2023.

#### Functions

This project is structured around four key functions:

##### *Analyzing current products across consumer subgroups*

-   *identify_products*

    -   Identifying products from product catalog based on targeted traits listed in product description.

    -   Requires product catalog, specific product traits, and product type.

-   *product_recommender*

    -   Analyzing product reviews based on review profile and designated traits.

    -   Requires past reviews, identified product output from previous function, product type, and optional inputs to filter on more traits, and analyze across profiles of skin type, skin tone, hair color, and eye color.

##### *Testing future products*

-   *optimize*

    -   Optimizing combinations of product descriptions for highest approval in consumer demographic subgroups.

    -   Requires a linear fitted model that predicts rating from product traits and reviewer attributes, subgroups including the reviewer attributes, an objective to determine how to optimize, the maximum amount of traits a product may have, and the number of trait combinations allowed to be returned.

-   *simulate_product_launch*

    -   Simulating profile-specific consumer reviews based on historic data.

    -   Requires past reviews with reviewer profiles and product traits, and a subset of product traits to simulate reviews for

Further information of functions can be found within their respective files, as well as visualizations of the workflow within the Design Diagrams folder.

#### Scripts

Each of the four functions are contained within their own R scripts, with the *test* file offering both samples of function uses and various checks for accuracy. These checks include toy examples to guarantee that data is in the correct form when inputting, and that edge/extreme cases are properly addressed.

#### Libraries

The following libraries are required for utilizing these functions:

-   tidyverse:Reading data files (readr), Data manipulation and organization (dplyr), visualization (ggplot), and string manipulation (stringr)

-   rlang: Conditioning for writing functions.

-   fuzzyjoin: Joining data with more complicated formatting

-   testthat: Performing function tests.

### Demo

Following the Sephora dataset linked earlier in this document, a user can complete a demonstration analysis from running the code contained in the Sephora Results folder. This allows and individual to analyze Moisturizers titled "vegan", "cruelty-free", and "hydrating" across the four skin types attributed by reviewer profiles.

#### 
