# MLB Hitter Valuation Model

An analysis of MLB position players (2022-2024) that utilizes log-linear regression to model a player's market value based on performance, age, and availability.

## Significance

When free agency arrives, general managers and staff are faced with tough decisions. Who should they re-sign? Who should they let walk? They are constantly tasked with determining a player's numerical value. Through this project, I provide predictive models and visualizations that showcase varying methods of how hitters are valued by a front office.

## Findings

After creating 4 unique log-linear regression models (one of which included all 12 input variables), it was revealed that the best predictor of a player's contractual value was the Pure Hitting Model. Although this model only incorporated 3 of the 12 input variables, it performed almost identically to the 12-input Naive Model that was overfit for the data. With a test RMSE value of only 0.032 higher than the Naive Model after training, the Pure Hitting Model revealed that when it comes to contract negotiations, there are 3 variables that play the biggest roles: age, AB, and wOBA. In other words, I found that front offices value age, durability, and offensive production the most when it comes to free agency. This was a rather surprising finding since I was confident that the WAR model would perform the best since it incorporates both offensive and defensive metrics, but it was likely held back by the fact it was limited to 2 input variables.

## Challenges

The biggest drawback of this project was finding a clean salary dataset that could be joined with the hitting statistics. Despite MLB salaries being widely known, there was no source that had readily available files for download. Additionally, once the data had been merged, there were many players missing salaries or listed incorrectly altogether. As a result, this made it difficult to ensure a completely unbiased analysis since many players had to be dropped. If a cleaner salary dataset had been available, the overall development and findings of the project would likely be more informative.

## Notebooks

* **[Data Cleaning Notebook](1_mlb_data_cleaning.md)** ([.Rmd](1_mlb_data_cleaning.Rmd))
* **[Exploratory Analysis Notebook](2_mlb_data_analysis.md)** ([.Rmd](2_mlb_data_analysis.Rmd))

## Sources

* **Hitting Statistics (2022–2024):** [FanGraphs](https://fangraphs.com)
* **MLB Salary Data:** Sourced from [cwhkami007's GitHub Repository](https://github.com/cwhkami007/Lahmann-Baseball-Database-2025-2026-Salary-Updated-2024-/blob/main/moneyballdatabase/Salaries.csv)
