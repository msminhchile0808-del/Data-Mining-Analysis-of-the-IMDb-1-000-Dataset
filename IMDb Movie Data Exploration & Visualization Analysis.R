# Reading IMDb Dataset From CSV File

imdb.data = read.csv("imdb.csv",na.strings=c("NA",""))

# Check structure of the data
str(imdb.data)

# To work with categorical variables, we convert key variables to factors.
imdb.data$Genre = as.factor(imdb.data$Genre)
imdb.data$Director = as.factor(imdb.data$Director)

# For barplots, or keep numeric for trend plots
imdb.data$Year = as.factor(imdb.data$Year)

# Confirm structure of the data again
str(imdb.data)

# We detect missing values in data analysis to identify how many values are 
# missing, calculate their percentage, and assess their impact on each attribute, 
# ensuring accurate and reliable results.

# Rating is a critical variable for movie analysis since mostly everyone look at
# the imdb rating to judge a movie. If a lot of ratings are missing, it affects
# nearly every plot or comparison we make.

# Detecting Missing Values
is.na(imdb.data$Rating)

# Determines the number of missing values
sum(is.na(imdb.data$Rating) == TRUE)

# Percentage of missing values
sum(is.na(imdb.data$Rating) == TRUE) / length(imdb.data$Rating)

# Percent missing values for all attributes 
sapply(imdb.data,function(df){ sum(is.na(df)=TRUE)/length(df)})

# We see that 0.128% of the Revenue, in Millions, variable has missing data. 
# It means that 1, or 2, movies out of 1,000, the revenue information is not 
# available. This is a tiny proportion of missing data and is unlikely to affect
# the results of our analyses.

# We impute variables that are important for our analysis and have missing 
# values, such as Genre, to ensure we can include all movies in our 
# visualizations and results.

# Impute NAs (replace missing Genre with 'Unknown')
# Determine how many NA values in Genre variable:
table(imdb.data$Genre, useNA = "always")

# impute NAs with a Genre
imdb.data$Genre[which(is.na(imdb.data$Genre))] = 'Unknown'

# Make certain it was applied:
table(imdb.data$Genre, useNA = "always")

# BASE R
# Exploring Data and Visualizing Data
# Exploratory Data Visualization

# ** 1. Barplot: Number of Movies by Genre **
# I rotates the genre labels on the x-axis to be vertical, making them easier to
# read due to various genres. I also reduces the size of the x-axis label
# text to 70% to be readable.
# The data of Genre is already descriptive, so I don’t need to set
# custom names.
barplot(table(imdb.data$Genre),
        main="Movies by Genre"
        ,
        las=2, cex.names=0.7,
        col="lightpink")
# **Conclusion***: This plot displays how many movies in each genre. It shows
# the most common genres in the dataset. Adventure Romance/Thriller and
# Drama/Family have the tallest bars which means these genres are mosyt popular.

# ** 2. Barplot: Top 20 Most Frequent Directors **
# We want to see which directors have the most movies in the dataset. 
director_count = sort(table(imdb.data$Director), decreasing=TRUE)[1:20]
barplot(director_count, main="Top 20 Most Frequent Directors",las=3, col="gold")

# Conclusion: This barplot shows that Ridley Scott is the director who produces
#the most movies out of all in the dataset. Besides, we also can see which
#directors produces similar amount of movies to each other.

# ** 3. Barplot: Movies Released per Year **
# I want to see the trends in movie production over time.
years_count = table(imdb.data$Year)
barplot(years_count, main="Movies Released per Year",las=2, cex.names=0.7,col="orange")
# Conclusion: This plot shows that, approximately, 50-100 movies were produced
#every year from 2006 to 2013. Besides, the amount of movies were produced in
# 2016 increased dramatically, approximately over 250.

# ** 4. Histogram: Movie Ratings Distribution **
# Visualizing how movie ratings are distributed across all movies.
hist(imdb.data$Rating, main="Distribution of Movie Ratings", xlab = "Rating", 
     col="lightcoral", breaks=100)
# Conclusion: Most movies in this dataset have rating between 6 and 8 which
# means that most movies are rated as average to good.

# 5. Histogram: Movie Runtime Distribution
# Examing the typical length of movies in the dataset.
hist(imdb.data$Runtime..Minutes., main="Distribution of Movie Runtime",
     xlab = "Runtime (minutes)", col="lightgray", breaks=10)
# Conclusion: The plots shows that most movies in the dataset are 90-120 minutes long.

# 6. Histogram: Movie Revenue Distribution
#Visualzing the revenue of moveis, in Millions, are distributed across all movies.
his(imdb.data$Revenue..Millions.,main="Distribution of Movie Revenue", 
    xlab="Revenue (Millions)", col="lightgreen",breaks=100)
#Conclusion: Most movies have revenue lower than 200 Millions. Very few movies
# have revenue between 400-600 Millions

# 7. Histogram: Number of Votes.
hist(imdb.data$Votes, main="Distribution of Number of Votes",
     xlab="Votes", col="skyblue", breaks=100)
# Conclusion: The plot shows most movies have less than 500000 votes. Very few
# movies has rating between 1000000 - 1500000.

# 8. Scatter Plot: Runtime vs Rating
plot(imdb.data$Runtime..Minutes., imdb.data$Rating,main="Runtime vs Rating",
     xlab="Runtime (minutes)",ylab="Rating", col="red")
# Examing if longer movies tend to get higher (or lower) ratings.
# Conclusion: The plot shows movies are over 160 minutes long have rating
# between 7 to 9.

# 9. Scatter Plot: V otes vs Rating
plot(imdb.data$Votes, imdb.data$Rating, main="V otes vs Rating", xlab="V otes",
     ylab="Rating", col="orange")
# Examing if more popular movies (by votes) also get higher ratings.
# Conclusion: The plot shows movies have over 1000000 votes have rating 7.5 to 9.

# 10. Scatter Plot: Revenue vs Rating
plot(imdb.data$Revenue..Millions., imdb.data$Rating,main="Revenue vs Rating",
     xlab="Revenue (Millions)", ylab="Rating", col="navy")
# Examing if highly-rated movies tend to make more money.
# Conclusion: The plot shows movies have revenue over 600 Millions, have rating
# between 7 to 9.

# 11. Rating by Year
boxplot(Rating ~ Year, data = imdb.data, main = "Movie Ratings by Year",
        xlab = "Year", ylab = "Rating",col = "lightblue",las = 2, cex.axis = 0.7)
# This plot shows movie ratings have stayed mostly consistent from 2006 to 2016.
# Most films each year getting ratings between 6 and 8. There are a few low-rated
# movies every year, but overall it does not change much over time.




