install.packages('tidyverse')
install.packages('janitor')

library(tidyverse)
library(janitor)

#read the sales data
sales <- read_csv("C:\\Users\\user\\Desktop\\SuperStoreOrders.csv")

#View the sales data 
View(sales)

#take a look aat the structure of the data to understand what we are dealing with here
str(sales)

#check for missing values across all columns
sales %>% map(~sum(is.na(.)))

#clean the names to have them uniform across all columns
sales <- clean_names(sales)

colnames(sales)

#fix the order_date
sales$order_date <- as.Date(sales$order_date, format = '%d/%m/%Y')

#fix the ship_date
sales$ship_date <- as.Date(sales$ship_date, format = '%d/%m/%Y')

#check if both have been corrected accordingly
class(sales$order_date)
class(sales$ship_date)

# mutate the sales data to find only the years and months for future analysis
sales <- sales %>% mutate(year = format(order_date, '%Y'), month = format(order_date, '%m'))

# find the total amount of sales from the sales column
total_sales <- sum(sales$sales)

print(total_sales)

#find the total profits from the sales made
total_profit <- sum(sales$profit)

print(total_profit)

sales %>%
  group_by(year, month) %>%
  summarise(total_sales) %>%
  ggplot(aes(x = month, y = total_sales, group = year, color = year)) +
  geom_line() +
  geom_point() +
  labs(title = "Monthly Sales Trend")
