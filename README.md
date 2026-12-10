# House Rent Listings in India: R Analysis

Analysis of the Kaggle *House Rent Prediction* dataset (`House_Rent_Dataset.csv`, 4,746 listings across 6 Indian cities), written in R for the Programming for Data Analysis (PFDA) course at Asia Pacific University.

**Question:** what do listings open to families, to bachelors, or to both look like (rent, size, bedrooms, furnishing, city)?

## Files
| File | What it is |
|---|---|
| `PFDA_Assignment_Corrected.R` | Data cleaning first (impossible sizes, extreme price outliers), then analysis on the cleaned data (4,518 listings). |

This is a rebuild of the version I submitted for the course. The submitted version had no data cleaning and some wrong conclusions, which are corrected here.

## How to run
1. Download `House_Rent_Dataset.csv` from Kaggle and put it in a `data/` folder (not included here).
2. Open the script in R or RStudio and run it from the project folder.
3. The script uses base R only, so no packages are needed.

## Main findings
- 72% of listings are open to both groups. Family-only listings are 10.4% and bachelor-only 17.6%.
- Family listings ask for higher rent (median Rs.25,000 vs Rs.15,000 for open listings), but most of the gap comes from bigger houses, a concentration in Mumbai (39.7% of family listings vs 21.5% of all) and carpet-area measurement. Within the same city and area type, rent per sqft is about the same across groups.

## Limits
- Each row is a **listing**, and `Tenant Preferred` is what the **landlord** wants. Rent is the asking rent. The results do not show what tenants chose.
- Some city and group cells are small (e.g. Delhi family listings), so they are noted but not over-read.
- Planned next: regression of log(rent) on size, bedrooms, bathrooms, furnishing, area type, city and tenant group.

Dataset: Kaggle, *House Rent Prediction Dataset*. Check its licence before redistributing the data.
