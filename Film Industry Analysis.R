#Install packages6
install.packages("ggplot2")
install.packages("dplyr")
install.packages("lubridate")
#Load libraries
library(ggplot2)
library(dplyr)
library(lubridate)


#Load the Dataset
movies <- read.csv("C:\\3-2\\r-programming\\R project\\Top_200_Movies_Dataset_2023(Cleaned).csv")
head(movies)



#clean the revenue column
movies$Total.Gross <- gsub("[$,]", "", movies$Total.Gross)
movies$Total.Gross <- as.numeric(movies$Total.Gross)
movies$Release.Date <- as.Date(movies$Release.Date, format="%m/%d/%Y")

#Hit or Flop Classification
avg_gross <- mean(movies$Total.Gross, na.rm = TRUE)
movies$Result <- ifelse(movies$Total.Gross > avg_gross, "Hit", "Flop")
table(movies$Result)

#Graph Hit vs Flop
ggplot(movies, aes(x = Result, fill = Result)) +
  geom_bar() +
  ggtitle("Hit vs Flop Movies") +
  theme_minimal()

#Revenue distribution
ggplot(movies, aes(x = Total.Gross)) +
  geom_histogram(bins = 25, fill = "orange") +
  ggtitle("Revenue Distribution")


#Theater vs Revenue
ggplot(movies, aes(x = Theaters, y = Total.Gross)) +
  geom_point(color = "red") +
  ggtitle("Theaters vs Revenue")

#Top 10 highest grossing movies
top_movies <- movies %>%
  arrange(desc(Total.Gross)) %>%
  head(10)

ggplot(top_movies, aes(x = reorder(Title, Total.Gross), y = Total.Gross)) +
  geom_bar(stat = "identity", fill = "purple") +
  coord_flip() +
  ggtitle("Top 10 Highest Grossing Movies")


#Movies by distributor
ggplot(movies, aes(x = Distributor)) +
  geom_bar(fill = "green") +
  theme(axis.text.x = element_text(angle = 90)) +
  ggtitle("Movies by Distributor")


#Prediction model
movies$Result <- as.factor(movies$Result)

model <- glm(Result ~ Theaters,
             data = movies,
             family = binomial)

summary(model)



#Prediction Graph
pred <- predict(model, type = "response")

movies$Prediction <- ifelse(pred > 0.5, "Hit", "Flop")

ggplot(movies, aes(x = Prediction, fill = Prediction)) +
  geom_bar() +
  ggtitle("Predicted Hit vs Flop Movies") +
  theme_minimal()


