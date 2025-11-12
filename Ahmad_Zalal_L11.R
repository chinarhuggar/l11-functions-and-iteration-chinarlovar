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

# Ex 3: 

data1 <- my_data <- tibble( 
  temp = c(30, 40, 50), 
  day = c("Mon", "Tue", "Wed"), 
  snow = c(12, 0, 0)
)

data2 <- tibble( 
  temp = c(30, 40, 50), 
  day = c("Mon", "Tue", "Wed"), 
  snow = c(12, 0, 0)
)

statistics <- function(data, var){
  stat_things <- data|>
  summarize(mean = mean({{var}}, na.rm = TRUE),
            sd = sd({{var}}, na.rm = TRUE),
            count = n()
  )

  return(stat_things)
} 

statistics(data2, temp)




