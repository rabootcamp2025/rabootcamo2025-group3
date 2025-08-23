library(tidyverse)
library(haven)

##Read data
data2009 <- read_dta("D:/data_fig1/raw/0911.dta")

##sex列を0,1に変更
data2009 <- data2009 %>% 
  mutate(sex_dummy = case_when(
    sex == 1 ~ 1, 
    sex == 2 ~ 0,
    sex == 9 ~ NA_real_,
    TRUE     ~ NA_real_
  ))
##結果の確認
view(data2009 %>% 
       count(sex))

##race列を"white"とそれ以外に
view(data2009 %>%  
       count(race))
## "white" = 1,それ以外 0 
data2009 <- data2009 %>% 
  mutate(race_dummy = if_else(race == 1,1,0))
view(data2009 %>% 
       count(race_dummy))