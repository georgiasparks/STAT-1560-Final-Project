# README

### Summary & Purpose

This repository serves as a market research tool to analyze web-based beauty product catalogs and consumer reviews to simulate beauty product performance across various profiles and determine optimal term combinations. This project aims to answer the following practical foundational questions:

1.   Which specific product descriptive terms drive higher ratings across distinct consumer profiles?

2.   How is the approval for a new hypothetical product by a consumer profile given its known product traits expected to be distributed?

3.  Which combinations of descriptive for a product maximizes and minimizes performance across consumer subgroups?

### Design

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

-   *simulate_product_launch*

    -   Simulating profile-specific consumer reviews based on historic data.

Further information of functions can be found within their respective files.

#### Scripts

Each of the four functions are contained within their own R scripts, with the *test* file offering both samples of function uses and various checks for accuracy.

### Demo 

Within this repository, there is a demonstration utilizing Sephora products. This do

### 

### 
