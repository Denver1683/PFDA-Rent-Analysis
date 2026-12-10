#Denver Alfito Anggada
#PFDA Assignment Corrected
#Note: each row is a LISTING, not a tenant. tenant_preferred is who the landlord wants, and rent is the asking rent
#So "families prefer X" below means "listings open to families are mostly X"
#Part 1 is data cleaning, Part 2 is analysis on the cleaned data
#Put House_Rent_Dataset.csv inside a "data" folder
#PART 1: CLEANING
rent <- read.csv("data/House_Rent_Dataset.csv", stringsAsFactors = FALSE)
#Inspect: what do we actually have?
str(rent)               # column types
summary(rent)           # ranges; focus at Rent and Size
# Rent: The maximum rent, 3.500.000 is very far away from the rest of the numbers 
# (min, median, mean, 1st and 3rd quarter). So that 3.500.000 is an extreme outlier.
# Size: The minimum size 10 sqft is very small, likely to be an error
# Thus we must clean the data to pull more neutral conclusion
colSums(is.na(rent))    # check for missing values per column
sum(duplicated(rent))   # ensure no duplicate rows
#Assignment_Headers
names(rent) <- c("posted_on", "bhk", "rent", "size_sqft", "floor",
                 "area_type", "locality", "city", "furnishing",
                 "tenant_preferred", "bathrooms", "contact")
#Standardize date format
rent$posted_on <- as.Date(rent$posted_on, format = "%m/%d/%Y")

#Copy original data before manipulation or cleaning as a backup
rent_raw <- rent
#Now check for size again, how significant are these super small size in the dataset?
#According to https://www.foundone.in/insights/studio-apartment, typical smallest studio
#apartment is 200 sqft
table(rent$size_sqft < 200)
rent[rent$size_sqft < 200, c("bhk", "rent", "size_sqft", "city")]
#We can say that anything below 200sqft that has >1 BHK is simply impossible
#According to (https://plan7architect.com/how-big-should-a-bedroom-be-size-guide-ai2/)
#, smallest typical bedroom is 70 sqft. So remove anything with more than 1 bedroom but 
#the 2nd and so on bedroom is smaller than 70 sqft.
min_size <- 200 + (rent$bhk - 1) * 70 
too_small <- rent$size_sqft < min_size 
sum(too_small) #224 rooms are too small to make sense, based on the standard above
table(rent$city[too_small])
round(100 * table(rent$city[too_small]) / table(rent$city), 1) #Delhi got 22.8% of its data removed
#We therefore need to take Delhi's analysis with caution, due to likeliness of data error
#We remove these unlikely datas regardless
rent <- rent[!too_small, ] 
nrow(rent_raw) - nrow(rent)  #224 lines are removed based on the condition above, matching the
#amount of units we find too small to be possible

#Rent: how far out is "far"?
#Look for the 25% and 75% percentile
q   <- quantile(rent$rent, c(0.25, 0.75))
q
iqr <- q[2] - q[1] # The spread between 25% percentile and 75% percentile
upper <- q[2] + 1.5 * iqr
upper
sum(rent$rent > upper)
hist(log10(rent$rent))    # compare with hist(rent$rent)
#Based on the histogram, I see that it tend to be right skewed
#towards normal distribution. However, it doesn't seem to skewed to abnormality
cleaned_percentage <- (sum(rent$rent > upper)/nrow(rent))*100
cleaned_percentage
percentage <- (sum(rent$rent > upper)/nrow(rent_raw))*100
percentage
#Despite 466 listings to be above iqr upper fence, which are 10.3% of all the listings (cleaned)
# or 9,8% (relative to uncleaned data) in the data (Significant), we have no reason to remove due
# to no prove of anything wrong.

rent$ppsf     <- rent$rent / rent$size_sqft
rent$log_ppsf <- log10(rent$ppsf)
grp <- paste(rent$city, rent$area_type)

q1  <- ave(rent$log_ppsf, grp, FUN = function(v) quantile(v, 0.25))
q3  <- ave(rent$log_ppsf, grp, FUN = function(v) quantile(v, 0.75))
iqr <- q3 - q1

for (k in c(1.5, 2, 3))
  cat("k =", k, ":", sum(rent$log_ppsf > q3 + k * iqr), "rows flagged\n")

rent[rent$log_ppsf > q3 + 3 * iqr,
     c("rent", "bhk", "size_sqft", "city", "locality", "area_type")]



#But we still need to look closely to the expensive maximum price that are way too far from the
#Mean and median. So lets check the top 20 most expensive listings, see if there's anything off
top20 <- rent[order(rent$rent, decreasing=TRUE),][1:20, ]
top20[, c("rent", "bhk", "size_sqft", "city", "locality", "furnishing")]

#Only 3 properties are at least 1 million rupees. What particularly interesting is the property
#in row 1838, where the property isn't the biggest, but most expensive, despite only having 3 BHK
#and not being the largest. Based on https://alldoors.in/blogs/marathahalli-living-experience, 
#Marathahalli is also not an ultra luxurious like Juhu https://www.krahejacorphomes.com/blog/is-juhu-a-good-real-estate-investment/
#or Raheja Artesia, Worli https://www.krahejacorphomes.com/project/raheja-artesia-in-worli-south-mumbai/
#According to alldoors, top purchase price quoted is 25.000.000 per year, which is way less than
#3.500.000 x 12 = 42.000.000 a year. So the rent price of 3.500.000, while can't be confirmed 
#to be wrong, is an irregular outlier and therefore should be removed. Bangalore are also 
#typically less expensive than Mumbai.Which reinforces the statement.

#Another thing I notice from the top 20 properties are the one at row 3657 in Chennai. It is relatively
#small among the others at 950sqft, only has 2 BHK, and yet priced at 600.000
summary(rent$rent[rent$city=="Chennai"]) #Summarize listings in Chennai
# View(rent[rent$city == "Chennai", ]) #See listings in Chennai (interactive, RStudio only)
#From what's seen above, 600.000 is nearly double the 2nd most expensive listing, 330.000
#It is also far above every other Chennai listing (see below)
med_chennai <- median(rent$rent[rent$city == "Chennai"])
600000/med_chennai
#42x more expensive than the median of prices in Chennai. Which makes it an extreme outlier that are
#a suspect of data-entry error. Which is why we want to remove this
rent[c("1838", "3657"), c("rent", "bhk", "size_sqft", "city", "locality")]   # 1. check if I have the right rows
rent <- rent[!(rownames(rent) %in% c("1838", "3657")), ]                      # 2. remove them

#The same k = 3 rule above also flagged two more listings, row 105 and 2404
rent[c("105", "2404"), c("rent", "bhk", "size_sqft", "bathrooms", "city", "locality", "area_type", "ppsf")]
#Row 105: a 2 BHK of 950 sqft in Kolkata for Rs.180000, about Rs.190 per sqft. That is about 13x the median of Kolkata
#Carpet Area (about Rs.14), and Kolkata's median rent is only Rs.8500. Likely a data entry error (e.g. extra zero)
#Row 2404: a 4 BHK with 4 bathrooms in only 800 sqft in Delhi for Rs.350000, about Rs.437 per sqft. That is about 20x the
#median of Delhi Super Area (about Rs.21), and a 4 BHK in 800 sqft is also unlikely
#We remove both, because they are caught by the same rule as row 1838 and 3657
rent <- rent[!(rownames(rent) %in% c("105", "2404")), ]
nrow(rent) #4518 listings remain (4746 originally: 224 too small + 4 extreme price outliers)

# Floor
unique(rent$floor)[1:30]
parts <- strsplit(rent$floor, " out of ")
level_txt <- sapply(parts, `[`, 1) 
total_txt <- sapply(parts, `[`, 2)   
table(sapply(parts, `[`, 1))
#This makes some floor becoming misleading and some otheres are not integer
non_num <- level_txt[is.na(suppressWarnings(as.numeric(level_txt)))]
table(non_num)
#As we see here, there are 876 data for ground, 11 for Lower Basement, and 22 for
#Upper Basement. We will replace the words with 0, -2, and -1 for calculatability
no_out_of<- rent[is.na(total_txt), c("floor","bhk","size_sqft","city")]
nrow(no_out_of)
#There are 4 listings where don't know the building's total floor
#Now we're converting the Ground, Lower Basement, and Upper Basement as terms above
parts     <- strsplit(rent$floor, " out of ")     # recompute from the CURRENT rent
level_txt <- sapply(parts, `[`, 1)
rent$floor_level <- ifelse(level_txt == "Ground", 0,
                           ifelse(level_txt == "Upper Basement", -1,
                                  ifelse(level_txt == "Lower Basement", -2,
                                         suppressWarnings(as.numeric(level_txt)))))
sum(is.na(rent$floor_level)) #0, there are no floors with word left. All are now numeric.

#Declare Library
#Everything below uses base R only, so no need to install any package
#Check if there's any missing data
sum(is.na(rent)) #0, no missing data

#Prepare the tenant groups. "Bachelors/Family" is renamed to "Open to both" to make it easier to read
rent$tenant_preferred <- factor(rent$tenant_preferred,
                                levels = c("Family", "Bachelors", "Bachelors/Family"),
                                labels = c("Family", "Bachelors", "Open to both"))
#Helper functions, so we don't need to repeat the same code for each group
getmode <- function(v) {
  uniqv <- unique(v)
  uniqv[which.max(tabulate(match(v, uniqv)))]
}
by_group <- function(v, f) sapply(split(v, rent$tenant_preferred), f)   #apply a function to each group
row_pct  <- function(a, b) round(100 * prop.table(table(a, b), 1), 1)   #percentage within each group

#Q1
#How many listings does each tenant group have?
table(rent$tenant_preferred) #Family 469, Bachelors 794, Open to both 3255
round(100 * prop.table(table(rent$tenant_preferred)), 1) #10.4%, 17.6%, 72.0%
#According to the data above, 72% of the listings are open to both. Family listings are only 10.4% of the data,
#so every family result below is based on just 469 listings

#Q2
#What is the typical rent and size of each group?
#We use median here, because rent and size are right skewed
by_group(rent$rent, median)       #Family 25000, Bachelors 20000, Open to both 15000
by_group(rent$rent, getmode)      #15000, 10000, 15000
#The mode hides the gap between the groups (family's mode is only Rs.15000 while the median is Rs.25000),
#so we compare the median instead
by_group(rent$size_sqft, median)  #1000, 900, 850 sqft
by_group(rent$ppsf, median)       #23.1, 23.1, 17.8 rupees per sqft
#According to the data above, family listings ask for the highest rent (Rs.25000) and have the biggest size (1000 sqft)
#Note that this is the asking rent from the landlord, not the budget of the families

#Q3
#How many bedroom(s) do the listings of each group have?
bhk4 <- pmin(rent$bhk, 4) #4 means 4 or more
row_pct(rent$tenant_preferred, bhk4)
#According to the data above, 2 BHK is the most common in all groups (Family 44.8%, Bachelors 45.5%, Open to both 48.7%)
#However, family listings lean to bigger houses, 42% of them have 3 or more bedrooms
#(Bachelors 31%, Open to both 25%)

#Q4
#Do the listings mostly offer unfurnished, semi-furnished, or full furnished?
row_pct(rent$tenant_preferred, rent$furnishing)
#According to the data above, 53.5% of family listings and 49.3% of open to both listings are semi-furnished
#Bachelor listings are different, 49.4% of them are unfurnished (semi-furnished 38.9%)

#Q5
#How many bathroom(s) do the listings have?
bath4 <- pmin(rent$bathrooms, 4) #4 means 4 or more
row_pct(rent$tenant_preferred, bath4)
#According to the data above, 2 bathrooms is the most common in all groups (Family 53.7%, Bachelors 47.1%, Open to both 48.0%)
#Family listings have more bathrooms, 33.9% of them have 3 or more (Bachelors 23.5%, Open to both 18.6%)

#Q6
#Who handles the listing, the agent or the owner?
row_pct(rent$tenant_preferred, rent$contact)
#According to the data above, family and bachelor listings are handled by an agent about 52% of the time
#(Family 52.5%, Bachelors 52.4%), while 74.4% of open to both listings are handled by the owner

#Q7
#How is the size measured (carpet area or super area)?
row_pct(rent$tenant_preferred, rent$area_type)
#According to the data above, 83.1% of bachelor listings and 69.1% of family listings use Carpet Area,
#while 61.9% of open to both listings use Super Area
#This matters, because carpet area excludes the walls and shared space. So the same house looks smaller
#in carpet area than in super area, and its rent per sqft looks higher

#Q8
#Which floor are the listings on?
#floor_level is a number (Ground = 0, basements are negative), so we can use median
by_group(rent$floor_level, median) #Family 3, Bachelors 2, Open to both 2
#According to the data above, family listings are slightly higher (3rd floor) than the others (2nd floor)

#Q9
#Which city do the listings of each group mostly come from?
cities <- sort(unique(rent$city))
city_share <- sapply(c(list("All listings" = rent), split(rent, rent$tenant_preferred)),
                     function(g) setNames(as.numeric(round(100 * prop.table(table(factor(g$city, levels = cities))), 1)), cities))
city_share
#            All listings Family Bachelors Open to both
#Bangalore          19.3   12.2      16.8         21.0
#Chennai            19.5   22.2      16.9         19.8
#Delhi              10.3    2.3      17.3          9.8
#Hyderabad          18.0   18.8      12.2         19.3
#Kolkata            11.3    4.9      15.2         11.3
#Mumbai             21.5   39.7      21.7         18.8
barplot(t(city_share), beside = TRUE, legend.text = TRUE, args.legend = list(x = "topright"),
        main = "Share of listings by city (%)")
#We compare each group with the "All listings" column, not with 0%
#According to the data above, 39.7% of family listings are in Mumbai, while Mumbai is only 21.5% of all listings
#Family listings are rare in Delhi (2.3% vs 10.3%) and Kolkata (4.9% vs 11.3%)
#Bachelor listings are more common in Delhi (17.3% vs 10.3%) and less common in Hyderabad (12.2% vs 18.0%)
#Open to both listings follow the overall city share

#Q10
#Do families really pay more, or is it because of the city and area type?
tapply(rent$rent, rent$city, median)      #Bangalore 14500, Chennai 14000, Delhi 18000, Hyderabad 14500, Kolkata 8500, Mumbai 52000
tapply(rent$size_sqft, rent$city, median) #900, 900, 800, 1140, 750, 750
#Mumbai rent is 3 to 6 times higher than the other cities, even though its houses are the smallest
#Since 40% of family listings are in Mumbai, this pulls the family median rent up

#Now compare the rent per sqft of each group in the same city
round(tapply(rent$ppsf, list(rent$city, rent$tenant_preferred), median), 1)
#            Family Bachelors Open to both
#Bangalore     18.0      19.2         17.0
#Chennai       15.8      20.0         15.5
#Delhi         22.2      25.9         22.5
#Hyderabad     16.6      15.0         13.6
#Kolkata       12.2      14.3         12.6
#Mumbai        67.6      71.3         72.0
#And the rent per sqft of each area type in the same city
round(tapply(rent$ppsf, list(rent$city, rent$area_type), median), 1)
#Carpet Area always has a higher rent per sqft than Super Area in every city (e.g. Mumbai 76.1 vs 51.7),
#because less space is counted. Bachelor and family listings mostly use Carpet Area, so this alone raises their rent per sqft

#Compare the group within the same city AND area type
two_types <- rent[rent$area_type %in% c("Carpet Area", "Super Area"), ]
round(tapply(two_types$ppsf, list(paste(two_types$city, two_types$area_type), two_types$tenant_preferred), median), 1)
#According to the data above, once the city and area type are the same, the three groups cost about the same per sqft
#The gap is small and the order changes from row to row (e.g. Mumbai Carpet Area: Family 68.1, Bachelors 71.8, Open to both 78.7,
#but Delhi Carpet Area: Bachelors 27.1, Open to both 24.2)
#Some rows only have a few listings (Delhi family has only 4 Carpet Area and 7 Super Area), so we shouldn't read too much from them
kruskal.test(log_ppsf ~ tenant_preferred, data = rent) #p-value < 0.001
#The test says the groups are different overall, but the tables above show that most of the difference comes from
#the city and area type, not the tenant type

boxplot(log_ppsf ~ city, data = rent, main = "log10 rent per sqft by city")

#CONCLUSIONS
#1. 72% of the listings are open to both, family only listings are 10.4% and bachelor only listings are 17.6%
#2. A typical family listing is a 2-3 BHK, semi-furnished, has 2 or more bathrooms and is handled by an agent.
#   The median size is 1000 sqft and the median asking rent is Rs.25000
#   A typical bachelor listing is smaller (900 sqft), mostly unfurnished (49.4%) and almost always uses Carpet Area (83.1%).
#   The median asking rent is Rs.20000. An open to both listing is 850 sqft, Rs.15000, mostly Super Area (61.9%) and handled by the owner (74.4%)
#3. Family listings are concentrated in Mumbai (39.7% vs 21.5% of all listings), where the median rent is about Rs.52000.
#   Most of the rent gap between family and open to both listings comes from the bigger houses, Mumbai and the Carpet Area measurement,
#   not from a higher price per sqft in the same city and area type