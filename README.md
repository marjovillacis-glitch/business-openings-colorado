Business Openings in Underserved ZIP Codes of Denver (2020–2025)
Overview

This project analyzes business openings in Colorado using the Business Entities in Colorado dataset
.
While the dataset spans the 1970s to the present, this analysis focuses on 2020–2025.

The goal is to understand how business creation has evolved in historically underserved areas of Denver, with a focus on growth trends and local dynamics.

Focus Area

Analysis highlights 8 ZIP codes in East Colfax, a historically underserved area with high crime rates and fewer business resources.

These ZIP codes are compared to the rest of Denver, providing a clear perspective on local vs. city-wide trends.

Dataset

Source: Colorado Secretary of State, official public dataset.

Filtered subset: Only businesses registered from 2020 to 2025.

Saved in repo: data/business_compare_clean.csv

Contents

business_analysis.R → R script for data cleaning, filtering, and visualization

business_trend_plot.pdf → line chart comparing business openings over time

data/ → filtered dataset CSV

Methodology

Cleaned and filtered data in R using tidyverse and lubridate.

Grouped openings by ZIP code and year.

Compared:

Absolute openings: total businesses opened each year

Growth trends: normalized to 2020 (index = 100) to compare relative growth

Key Insights

Total openings: The rest of Denver shows higher absolute numbers (many more ZIP codes).

Growth trends: The 8 East Colfax ZIP codes follow a distinct pattern, reflecting slower recovery or growth in certain years compared to the city average.

This suggests that looking at relative growth reveals dynamics hidden by absolute counts.

Visualizations

business_trend_plot.pdf: line chart comparing business openings over time for selected ZIPs vs. the rest of Denver.

Each line shows index 2020 = 100, helping compare growth trends across areas.

Next Steps

Explore correlations with demographic and socioeconomic data (income, ethnicity, crime rates).

Add more ZIP codes for comparison and include business closures.

Build an RMarkdown report to combine code, visuals, and narrative storytelling.

Contributions

Contributions, suggestions, and feedback are welcome!
