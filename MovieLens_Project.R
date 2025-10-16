#############################
##### MovieLens Project #####
#############################

# Libraries
library(tidyverse)
library(caret)
library(gridExtra)
library(dslabs)
ds_theme_set() # graphics format

#### Charge the data ####
options(timeout = 120)

# Download the data only if it is not already in the working directory
dl <- "ml-10M100K.zip"
if(!file.exists(dl))
  download.file("https://files.grouplens.org/datasets/movielens/ml-10m.zip", dl)

# Unzip the ratings file
ratings_file <- "ml-10M100K/ratings.dat"
if(!file.exists(ratings_file))
  unzip(dl, ratings_file)

# Unzip the movies file 
movies_file <- "ml-10M100K/movies.dat"
if(!file.exists(movies_file))
  unzip(dl, movies_file)

#### Preparing  the dataset ####
# The ratings and movies data are loaded, parsed, and merged to construct the project's dataset
# Using stringr functions to separate columns by '::'
ratings <- as.data.frame(str_split(read_lines(ratings_file), fixed("::"), simplify = TRUE),
                         stringsAsFactors = FALSE)
# Rename the columns
colnames(ratings) <- c("userId", "movieId", "rating", "timestamp")
# Recode the variables and showing the top 10 rows of the dataset
ratings <- ratings %>%
  mutate(userId = as.integer(userId),
         movieId = as.integer(movieId),
         rating = as.numeric(rating),
         timestamp = as.integer(timestamp))
ratings %>% head(10) %>% knitr::kable() # format of the table

# Same process with movies data
movies <- as.data.frame(str_split(read_lines(movies_file), fixed("::"), simplify = TRUE),
                        stringsAsFactors = FALSE)
colnames(movies) <- c("movieId", "title", "genres")
movies <- movies %>%
  mutate(movieId = as.integer(movieId))
movies %>% head(10) %>% knitr::kable()

# Getting the final dataset called movielens with join functions
movielens <- left_join(ratings, movies, by = "movieId") # variable in common movieId
# Showing first 10 rows of movielens
movielens %>% head(10) %>% knitr::kable()

#### Exploring and visualizing the dataset ####

# Unique users and movies with n_distinct function from tidyverse 
movielens %>% summarise(Users  = n_distinct(userId),
                        Movies = n_distinct(movieId)) %>% knitr::kable()

# Frequency of ratings with a chart
movielens %>% 
  group_by(rating) %>% 
  summarise(n = n()) %>% 
  ggplot(aes(rating, n/10^6)) + 
  geom_bar(stat = "identity", fill = "#415a77") + xlab("Rating") +  ylab("Frequency") + 
  labs(title = "Frequency of ratings", subtitle = "Millions", # title
       caption = "Source: Prepared by the author using data from GropLens.") + # source
  theme(plot.caption = element_text(hjust = 0), panel.grid.major = element_blank(), # remove the grid
        panel.grid.minor = element_blank())

# Ratings per movie
movielens %>% group_by(movieId) %>% summarise("N. of ratings" = n()) %>% 
  select("N. of ratings") %>% summary("N. of ratings") %>% knitr::kable()

# Ratings per user
movielens %>% group_by(userId) %>% summarise("N. of users" = n()) %>% 
  select("N. of users") %>% summary("N. of users") %>% knitr::kable()

# Showing the distribution of Movies and Users
# p1: distribution of movies
p1 <- movielens %>% group_by(movieId) %>% summarise(n = n()) %>%
  ggplot(aes(n)) + geom_histogram(fill = "#415a77", color = "#e0e1dd") +
  scale_x_log10() + xlab("Amount of ratings (log10)") + ylab("Count") + # x axis in log 10 scale
  labs(title = "Movies", caption = "Source: Prepared by the author using data from GropLens.") + 
  theme(plot.caption = element_text(hjust = 0, size = 7), 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank())
# p2: distribution of users
p2 <- movielens %>% group_by(userId) %>% summarise(n = n()) %>%
  ggplot(aes(n)) + geom_histogram(fill = "#778da9", color = "#e0e1dd") +
  scale_x_log10() + xlab("Amount of ratings (log10)") + ylab("Count") + 
  labs(title = "Users", caption = "Source: Prepared by the author using data from GropLens.") + 
  theme(plot.caption = element_text(hjust = 0, size = 7), 
        panel.grid.major = element_blank(), panel.grid.minor = element_blank())
# Getting together
grid.arrange(p1, p2, ncol = 2) # two columns

# Showing the top 10 best and worst movies by rating based on data
# movies with 135 or more amount of ratings (median)
movielens %>% group_by(title) %>% summarise(rating = mean(rating), n = n()) %>% 
  filter(n >= 135) %>% 
  arrange(desc(rating)) %>% head(10) %>% knitr::kable()

movielens %>% group_by(title) %>% summarise(rating = mean(rating), n = n()) %>% 
  filter(n >= 135) %>% 
  arrange(rating) %>% head(10) %>% knitr::kable()

# Scatterplot amount of ratings and rating mean
movielens %>% 
  group_by(movieId) %>% 
  summarise(rating = mean(rating), n = n()) %>%
  select(rating, n) %>% 
  data.frame() %>% #cor() %>% 
  ggplot(aes(n, rating)) + geom_point(alpha = 0.2) + 
  # adding a loess regression line
  geom_smooth(method = "loess") + xlab("Amount of ratings") + ylab("Rating mean") +
  labs(title = "Amount of ratings and rating mean", 
       caption = "Source: Prepared by the author using data from GropLens.") + 
  theme(plot.caption = element_text(hjust = 0), panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())

# Time series amount of ratings per week
# It is needed to use the date function to transform the timestamp variable to the week date format
movielens %>% 
  mutate(weeks = round_date(date(timestamp), unit = "week")) %>% 
  group_by(weeks) %>% 
  summarise(n = n()) %>% 
  ggplot(aes(weeks, n)) + 
  geom_line(colour = "#415a77") + scale_y_continuous(trans = "log10") + 
  xlab("Weeks") + ylab("Amount of ratings (log10)") + 
  labs(title = "Amount of ratings per week, 1995-2009", 
       caption = "Source: Prepared by the author using data from GropLens.") + 
  theme(plot.caption = element_text(hjust = 0), panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())

# Dot plot weeks and rating mean
movielens %>% 
  mutate(weeks = round_date(date(timestamp), unit = "week")) %>% 
  group_by(weeks) %>% summarise(w_mean = mean(rating)) %>% 
  ggplot(aes(weeks, w_mean)) + geom_point(colour = "#415a77") + 
  # adding a linear regression line
  geom_smooth() +  xlab("Weeks") + ylab("Rating mean") + 
  labs(title = "Average of ratings per week, 1995-2009", 
       caption = "Source: Prepared by the author using data from GropLens.") + 
  theme(plot.caption = element_text(hjust = 0), 
        panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank())

# Most and less popular genres
# Showing the top 10 most popular and least popular genres
movielens %>% group_by(genres) %>% summarise(n = n(), rmean = mean(rating)) %>%
  arrange(desc(n)) %>% head(10) %>% knitr::kable()

movielens %>% group_by(genres) %>% summarise(n = n(), rmean = mean(rating)) %>%
  arrange(desc(n)) %>% tail(10) %>% knitr::kable()

#### Implementing the recommendation system ####
# Data partition with createDataPartition function
# Final hold-out test set will be 10% of MovieLens data
set.seed(1, sample.kind = "Rounding") 
test_index <- createDataPartition(y = movielens$rating, times = 1, p = 0.1, list = FALSE)
edx <- movielens[-test_index,]
temp <- movielens[test_index,]

# Make sure userId and movieId in final hold-out test set are also in edx set
final_holdout_test <- temp %>% 
  semi_join(edx, by = "movieId") %>%
  semi_join(edx, by = "userId")

# Add rows removed from final hold-out test set back into edx set
removed <- anti_join(temp, final_holdout_test)
edx <- rbind(edx, removed)

# Loss function RMSE
RMSE <- function(true_ratings, predicted_ratings){
  sqrt(mean((true_ratings - predicted_ratings)^2))
}

# Rating's average
mu_hat <- mean(edx$rating)

## Just the average Model
naive_rmse <- RMSE(final_holdout_test$rating, mu_hat)
naive_rmse %>% knitr::kable(col.names = "RMSE")

## Movie + User Effect Model
# movie effect
movie_avgs <- edx %>% 
  group_by(movieId) %>% 
  summarise(b_i = mean(rating - mu_hat))

# user effect
user_avgs <- edx %>% 
  left_join(movie_avgs, by = "movieId") %>% 
  group_by(userId) %>% 
  summarise(b_u = mean(rating - mu_hat - b_i))

# prediction
predicted_ratings <- final_holdout_test %>% 
  left_join(movie_avgs, by = "movieId") %>% 
  left_join(user_avgs, by = "userId") %>% 
  mutate(pred = mu_hat + b_i + b_u) %>% 
  pull(pred)

# calculating the RMSE
rmse_model1 <- RMSE(predicted_ratings, final_holdout_test$rating)
rmse_model1  %>% knitr::kable(col.names = "RMSE")

## Movie + User + Week Effect Model
# week effect
weeks_avgs <- edx %>% 
  left_join(movie_avgs, by = "movieId") %>% 
  left_join(user_avgs, by = "userId") %>% 
  mutate(weeks = round_date(date(timestamp), unit = "week")) %>% 
  group_by(weeks) %>% summarise(w_iu = mean(rating - mu_hat - b_i - b_u))

# prediction
predicted_ratings <- final_holdout_test %>% 
  mutate(weeks = round_date(date(timestamp), unit = "week")) %>% 
  left_join(movie_avgs, by = "movieId") %>% 
  left_join(user_avgs, by = "userId") %>% 
  left_join(weeks_avgs, by = "weeks") %>% 
  mutate(pred = mu_hat + b_i + b_u + w_iu) %>% 
  pull(pred)

# calculating the RMSE
rmse_model2 <- RMSE(predicted_ratings, final_holdout_test$rating)
rmse_model2 %>% knitr::kable(col.names = "RMSE")

## Movie + User + Week Effect Model
# genre effect
genre_avgs <- edx %>% 
  mutate(weeks = round_date(date(timestamp), unit = "week")) %>% 
  left_join(movie_avgs, by = "movieId") %>% 
  left_join(user_avgs, by = "userId") %>% 
  left_join(weeks_avgs, by = "weeks") %>% 
  group_by(genres) %>% summarise(g_iu = mean(rating - mu_hat - b_i - b_u - w_iu))

# predictions
predicted_ratings <- final_holdout_test %>% 
  mutate(weeks = round_date(date(timestamp), unit = "week")) %>% 
  left_join(movie_avgs, by = "movieId") %>% 
  left_join(user_avgs, by = "userId") %>% 
  left_join(weeks_avgs, by = "weeks") %>%
  left_join(genre_avgs, by = "genres") %>% 
  mutate(pred = mu_hat + b_i + b_u + w_iu + g_iu) %>% 
  pull(pred)

# calculating the RMSE
rmse_model3 <- RMSE(predicted_ratings, final_holdout_test$rating)
rmse_model3 %>% knitr::kable(col.names = "RMSE")

#### Regularization ####
# movie average
mu <- mean(edx$rating)
# lambda obtained after the cross validation process
lambda <- 0.5

## Regularized Movie + User Effect Model
# regularized movie effect
b_i <- edx %>% 
  group_by(movieId) %>% 
  summarise(b_i = sum(rating - mu)/(n() + lambda))

# regularized user effect
b_u <- edx %>%
  left_join(b_i, by = "movieId") %>%
  group_by(userId) %>%
  summarize(b_u = sum(rating - b_i - mu)/(n() + lambda))

# prediction 
predicted_ratings <- final_holdout_test %>%
  left_join(b_i, by = "movieId") %>%
  left_join(b_u, by = "userId") %>%
  mutate(pred = mu + b_i + b_u) %>%
  pull(pred)

# calculating the RMSE
rmse_model4 <- RMSE(predicted_ratings, final_holdout_test$rating)
rmse_model4 %>% knitr::kable(col.names = "RMSE")

## Regularized Movie + User + Week Effect Model
# lambda obtained after the cross validation process
lambda <- 0.5

# regularized week effect
w_iu <- edx %>% 
  left_join(b_i, by = "movieId") %>%
  left_join(b_u, by = "userId") %>%
  mutate(weeks = round_date(date(timestamp), unit = "week")) %>% 
  group_by(weeks) %>% summarise(w_iu = sum(rating - b_i - b_u - mu)/(n() + lambda))

# prediction
predicted_ratings <- final_holdout_test %>%
  mutate(weeks = round_date(date(timestamp), unit = "week")) %>%
  left_join(b_i, by = "movieId") %>%
  left_join(b_u, by = "userId") %>%
  left_join(w_iu, by = "weeks") %>% 
  mutate(pred = mu + b_i + b_u + w_iu) %>%
  pull(pred)

# calculating the RMSE
rmse_model5 <- RMSE(predicted_ratings, final_holdout_test$rating)
rmse_model5 %>% knitr::kable(col.names = "RMSE")

## Regularized Movie + User + Week + Genre Effect Model
# lambda obtained after the cross validation process
lambda <- 0.5

# regularized genre effect
g_iu <- edx %>% 
  left_join(b_i, by = "movieId") %>%
  left_join(b_u, by = "userId") %>%
  mutate(weeks = round_date(date(timestamp), unit = "week")) %>%
  left_join(w_iu, by = "weeks") %>% 
  group_by(genres) %>% summarise(g_iu = sum(rating - b_i - b_u - w_iu - mu)/(n() + lambda))

# prediction
predicted_ratings <- final_holdout_test %>%
  mutate(weeks = round_date(date(timestamp), unit = "week")) %>%
  left_join(b_i, by = "movieId") %>%
  left_join(b_u, by = "userId") %>%
  left_join(w_iu, by = "weeks") %>% 
  left_join(g_iu, by = "genres") %>% 
  mutate(pred = mu + b_i + b_u + w_iu + g_iu) %>%
  pull(pred)

# calculating the RMSE
rmse_model6 <- RMSE(predicted_ratings, final_holdout_test$rating)
rmse_model6 %>% knitr::kable(col.names = "RMSE")

#### Cross-validation ####
# lambdas
lambdas <- seq(0, 10, 0.25)

# The following code may take several minutes to execute, depending on computing power
# The outcomes are shown in comments
# Make sure to use the training set in prediction
## Regularized Movie + User Effect Model

rmses <- sapply(lambdas, function(l){
  mu <- mean(edx$rating)
  b_i <- edx %>% 
    group_by(movieId) %>% 
    summarise(b_i = sum(rating - mu)/(n()+l))
  b_u <- edx %>% 
    left_join(b_i, by = "movieId") %>% 
    group_by(userId) %>% 
    summarise(b_u = sum(rating - b_i - mu)/(n()+l))
  predicted_ratings <- edx %>% 
    left_join(b_i, by = "movieId") %>% 
    left_join(b_u, by = "userId") %>% 
    mutate(pred = mu + b_i + b_u) %>% 
    pull(pred)
  return(RMSE(predicted_ratings, edx$rating))
})

qplot(lambdas, rmses)
lambdas[which.min(rmses)] # 0.5
min(rmses) # 0.8567

## Regularized Movie + User + Week Effect Model 

rmses <- sapply(lambdas, function(l){
  mu <- mean(edx$rating)
  b_i <- edx %>% 
    group_by(movieId) %>% 
    summarise(b_i = sum(rating - mu)/(n()+l))
  b_u <- edx %>% 
    left_join(b_i, by = "movieId") %>% 
    group_by(userId) %>% 
    summarise(b_u = sum(rating - b_i - mu)/(n()+l))
  w_iu <- edx %>% 
    left_join(b_i, by = "movieId") %>%
    left_join(b_u, by = "userId") %>%
    mutate(weeks = round_date(date(timestamp), unit = "week")) %>% 
    group_by(weeks) %>% summarise(w_iu = sum(rating - b_i - b_u - mu)/(n() + l))
  predicted_ratings <- edx %>% 
    mutate(weeks = round_date(date(timestamp), unit = "week")) %>%
    left_join(b_i, by = "movieId") %>% 
    left_join(b_u, by = "userId") %>% 
    left_join(w_iu, by = "weeks") %>% 
    mutate(pred = mu + b_i + b_u + w_iu) %>% 
    pull(pred)
  return(RMSE(predicted_ratings, edx$rating))
})

qplot(lambdas, rmses)
lambdas[which.min(rmses)] # 0.5
min(rmses) # 0.8566

## Regularized Movie + User + Week + Genre Effect Model

rmses <- sapply(lambdas, function(l){
  mu <- mean(edx$rating)
  b_i <- edx %>% 
    group_by(movieId) %>% 
    summarise(b_i = sum(rating - mu)/(n()+l))
  b_u <- edx %>% 
    left_join(b_i, by = "movieId") %>% 
    group_by(userId) %>% 
    summarise(b_u = sum(rating - b_i - mu)/(n()+l))
  w_iu <- edx %>% 
    left_join(b_i, by = "movieId") %>%
    left_join(b_u, by = "userId") %>%
    mutate(weeks = round_date(date(timestamp), unit = "week")) %>% 
    group_by(weeks) %>% summarise(w_iu = sum(rating - b_i - b_u - mu)/(n() + l))
  g_iu <- edx %>% 
    left_join(b_i, by = "movieId") %>%
    left_join(b_u, by = "userId") %>%
    mutate(weeks = round_date(date(timestamp), unit = "week")) %>%
    left_join(w_iu, by = "weeks") %>% 
    group_by(genres) %>% summarise(g_iu = sum(rating - b_i - b_u - w_iu - mu)/(n() + l))
  predicted_ratings <- edx %>% 
    mutate(weeks = round_date(date(timestamp), unit = "week")) %>%
    left_join(b_i, by = "movieId") %>% 
    left_join(b_u, by = "userId") %>% 
    left_join(w_iu, by = "weeks") %>% 
    left_join(g_iu, by = "genres") %>% 
    mutate(pred = mu + b_i + b_u + w_iu + g_iu) %>% 
    pull(pred)
  return(RMSE(predicted_ratings, edx$rating))
})

qplot(lambdas, rmses)
lambdas[which.min(rmses)] # 0.5
min(rmses) # 0.8563

#### Results ####
# Getting the outcomes together
options(digits = 4) # up to four digits to see the differences between RMSE's
rmse_results <- tibble(Method = c("Just the avarage",
                                  "Movie + User Effects Model",
                                  "Movie + User + Week Effects Model",
                                  "Movie + User + Week + Genre Effects Model",
                                  "Regularized Movie + User Effects Model",
                                  "Regularized Movie + User + Week Effects Model",
                                  "Regularized Movie + User + Week + Genre Effects Model"),
                       RMSE = c(naive_rmse,rmse_model1,rmse_model2,rmse_model3,rmse_model4,
                                rmse_model5, rmse_model6)) %>% knitr::kable()
rmse_results




