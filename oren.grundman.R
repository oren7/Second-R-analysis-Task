# Analyzing Data Science Salaries ----------------------------------------
library(dplyr)
DS_salaries <- read.csv("ds_salaries.csv")
# Question 1 --------------------------------------------------------------
q1a <- DS_salaries |> pull(job_title) |> unique()|>length()
q1b <- DS_salaries |> group_by(job_title) |> summarise(total = n()) |> arrange(desc(total)) |> head(3)
q1c <- DS_salaries |> filter(salary_currency != "USD") |> nrow()
# Question 2 -------------------------------------------------------------
q2<- DS_salaries |> mutate(is_foreign = employee_residence != company_location) |> group_by(is_foreign) |> summarise(avg_salary= mean(salary_in_usd))
#because q2 indicates that non-foreign employes are more expensive, we can safley assume that the companies are resorting to cheap labour.

# Question 3 --------------------------------------------------------------
q3 <- DS_salaries |> filter(experience_level != "EX")  |> group_by(work_year) |> arrange(work_year,desc(salary_in_usd)) |>  slice_head(n=2) |> select(work_year, experience_level, job_title, salary_in_usd)
# Question 4 --------------------------------------------------------------
q4 <- DS_salaries |> filter(remote_ratio!=100, employment_type== "FT") |> group_by(remote_ratio) |> 
summarise(avg_salary = mean(salary_in_usd),sd_salary = sd(salary_in_usd),min_salary=min(salary_in_usd), max_salary=max(salary_in_usd))

# Plotting The Diamonds Data ----------------------------------------------
library(ggplot2)
library(viridisLite) #Did not understand why needed for my code in Q3...
# Question 1 --------------------------------------------------------------
(q5 <- ggplot(data = diamonds) +
 aes(x= carat, y= price) +
 geom_point(alpha=0.05) + 
 geom_smooth(method = "lm" ,color = "blue" , se= FALSE ) +
 ggtitle("Diamond price vs. carat", "with linear regression line") + 
 xlab("carat") + 
 ylab("price") + 
 theme_bw() +
 theme(panel.grid = element_blank()))

# Question 2 --------------------------------------------------------------
q6 <- diamonds |> mutate(price_per_carat = price/carat) |> group_by(cut) |> 
  summarise(avg_price_per_carat= mean(price_per_carat)) |> ggplot() +
  aes(x= avg_price_per_carat, y= cut) + geom_col() + 
  geom_label(aes(label=round(avg_price_per_carat)), hjust = 1.1) +
  ggtitle("Price per carat by cut") + xlab("Price per carat") +
  ylab("Diamond cut") + theme_minimal() + theme(panel.grid= element_blank())

# Question 3 --------------------------------------------------------------
q7 <- diamonds |> group_by(color,cut) |> summarise(mean_price=mean(price)) |> 
  ggplot() + aes(x=color,y=mean_price,fill=cut) + geom_col(position = "dodge") +
  ggtitle("Mean diamond price by color and cut") + xlab("Diamond color") +
  ylab("Mean price(USD)")





