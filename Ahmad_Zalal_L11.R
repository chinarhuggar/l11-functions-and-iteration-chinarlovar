# L11: functions and iteration ----
# Stat 301-1

# load packages ----


# Exercises ----

## Ex 1 ----

## function 1

numbers <- c(170, 180, 190, NA, NA)


na_prop <- function(input){
  
  na_mean = mean(is.na(input)) 
            
  na_mean
}

na_prop(numbers) 

## function 2 

#recreate x / sum(x, na.rm = TRUE)  

numbers_2 <- c(121, 352, 845, NA, NA) 

find_value_over_total <- function(vector){
  value_over_total = vector / sum(vector, na.rm = TRUE)  

  value_over_total
} 

find_value_over_total(numbers_2) 

## function 3 

#recreate round(x / sum(x, na.rm = TRUE) * 100, 1) 

numbers_3 <- c(56, 81, 95, NA, NA) 

percentage_to_tenth_of_value_over_total  <- function(vector){
  value_over_total = round(vector / sum(vector, na.rm = TRUE) * 100, 1)  
  
  value_over_total
} 

percentage_to_tenth_of_value_over_total (numbers_3)  

# Ex 2: 

# Write a function that returns how old you are in years, given your birthday (as `"YYYY-MM-DD"`). 

birthday <- "2000-01-01" 

#diff time period does not work
# (today() - ymd(birthday)) / years(1)  

# assumes ever year has 365.25 days
# yes works iwth duration object 

(today()-ymd(birthday))/dyears(1)

#takes into account leap years
#  interval object 

(ymd(birthday) %--% today())/years(1) 

#another interval
interval(ymd(birthday), today())/years(1) 

## function 

how_old_are_you <- function(birthday){
  age = (ymd(birthday) %--% today())/years(1) 
  
  age
} 

my_birthday <- "2002-12-14" 

how_old_are_you(my_birthday) 

# final 

how_old_are_you <- function(birthday){
  age = (ymd(birthday) %--% today())/years(1) 
  
  age
} 

my_birthday <- "2002-12-14" 

how_old_are_you(my_birthday)

# Ex 3: 

statistics <- function(data, var){
  stat_things <- data|>
    summarize(mean = mean({{var}}, na.rm = TRUE),
              sd = sd({{var}}, na.rm = TRUE),
              count = n()
    )
  
  return(stat_things)
} 

statistics(penguins, bill_length_mm) |> 
  knitr::kable()


# Ex 4: 

missing_observations_num <- function(data, x){
  data |> 
    summarize(sum = sum(is.na({{x}})))
} 

missing_observations_num(penguins, bill_depth_mm) |> 
  knitr::kable() 

# Ex 5: 

scatterplot <- function(data, x, y){
  data |> 
    ggplot(aes(x = {{x}}, y = {{y}})) + 
    geom_jitter() + 
    geom_smooth(method = "lm", se = FALSE) +
    labs(
      title = paste("Scatterplot of", as_label(enquo(y)), 
                    "vs", as_label(enquo(x)))
    )
} 

scatterplot(penguins, flipper_length_mm, body_mass_g) 

# Ex 6: 

# A)

penguins |>
  summarize(across(everything(), n_distinct)) |> 
  knitr::kable()

# B) 

penguins|> 
  summarize(across(.cols = where(is.numeric), ~ mean(.x, na.rm = TRUE))) |> 
  knitr::kable()

# Ex 7: 

A) 

penguins |>
  map_int(n_distinct) |> 
  knitr::kable()


B) 

penguins |>
  select(where(is.numeric)) |>
  map_dbl(mean, na.rm = TRUE) |> 
  knitr::kable()

# Ex 8: 

statistics <- function(data, var){
  data |>
    summarize(
      mean  = mean({{var}}, na.rm = TRUE),
      sd    = sd({{var}}, na.rm = TRUE),
      count = n()
    )
}

numeric_cols <- c("bill_length_mm", "bill_depth_mm", "flipper_length_mm", "body_mass_g", "year")

results <- list()

for (i in numeric_cols) {
  var_2 <- sym(i)                     
  results[[i]] <- statistics(penguins, !!var_2) 
}


final_results <- bind_rows(results, .id = "variable")

final_results |>
  knitr::kable() 

# Ex 9: 

if (!dir.exists("plots")) {
  dir.create("plots")
}

for (col in names(penguins)) {
  
  p <- NULL   
  
  if (is.numeric(penguins[[col]])) {
    
    p <- ggplot(penguins, aes(x = .data[[col]])) +
      geom_histogram(bins = 30, fill = "skyblue", color = "black") +
      labs(title = paste("Distribution of", col),
           x = col, y = "Count")
    
  } else {
    
    p <- ggplot(penguins, aes(x = .data[[col]])) +
      geom_bar(fill = "indianred3", color = "black") +
      labs(title = paste("Count of", col),
           x = col, y = "Count")
  }
  
  print(p)
  
  ggsave(
    filename = paste0("plots/", col, ".png"),
    plot = p
  )
} 

# Ex 10: 

mpg_new <- mpg

factor_vars <- c("manufacturer", "model", "trans", "drv", "fl", "class", "year", "cyl")

for(col in factor_vars) {
  mpg_new[[col]] <- as.factor(mpg_new[[col]])
}

str(mpg_new) 

# Ex 11: 

#A) 

files <- dir("data/", pattern = "\\.csv$", full.names = TRUE)
files

file_list <- list()

for (i in seq_along(files)) {
  file_list[[i]] <- read.csv(files[i])
}

names(file_list) <- basename(files)

str(file_list)
 
#B) 

all_data <- data.frame()

for (i in seq_along(files)) {
  df <- read.csv(files[i])
  all_data <- rbind(all_data, df)
}

str(all_data) 

# Grad Challenge 

penguins_summary <- penguins |>
  summarize(
    across(
      .cols = where(is.numeric),
      .fns = list(
        mean  = ~ mean(.x, na.rm = TRUE),
        sd    = ~ sd(.x, na.rm = TRUE),
        count = ~ n()
      )
    )
  )

penguin_pivot <- penguins_summary |>
  pivot_longer(
    cols = everything(),
    names_to = c("variable", "stat"),
    names_pattern = "(.*)_(mean|sd|count)$",
    values_to = "value"
  ) |>
  pivot_wider(
    names_from = stat,
    values_from = value
  )

penguin_pivot |> 
  knitr::kable()
