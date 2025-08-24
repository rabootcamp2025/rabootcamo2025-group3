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

##income_wageの999999とマイナスを0に
data2009 <- data2009 %>% 
  mutate(incwage_rev = if_else(incwage == 999999 | incwage < 0 , 0, incwage))
data2009 <- data2009 %>% 
  mutate(incbus00_rev = if_else(incbus00 == 999999 | incbus00 < 0 , 0, incbus00))

##wage_business_farm収入を１つに
data2009 <- data2009 %>% 
  mutate(incwbf = incwage_rev + incbus00_rev)

##incwbfをCPIで調整
data2009 <- data2009 %>% 
  mutate(incwbf09 = case_when(
    year == 2009 ~ incwbf,
    year == 2010 ~ incwbf * 315/320.2,
    year == 2011 ~ incwbf * 315/330.3
  ))
mean(data2009$incwbf)
mean(data2009$incwbf09)

#Annual Minimum Wage: $2009 values (1/2 * 2009 minwage*full time/ full year hours) 
min09 <- 0.5 * 7.25 * 35 * 40

#army_dummyをつくる
data2009 <- data2009 %>% 
  mutate(army_dummy = if_else(occ1950 == 595,1,0))

##fulltimeかつfulldaysをあらわすダミーの作成
data2009 <- data2009 %>% 
  mutate(fulltime_fullyear_dummy = if_else(uhrswork >= 35 & wkswork2 >=4 , 1, 0 ))

##年齢をagegroupに変換
data2009 <- data2009 %>% 
  mutate(agegroup = case_when(
    age>=25 & age<30 ~ 1,
    age>=30 & age<35 ~ 2,
    age>=35 & age<40 ~ 3,
    age>=40 & age<45 ~ 4,
    age>=45 & age<50 ~ 5,
    age>=50 & age<55 ~ 6,
    age>=55 & age<60 ~ 7,
    age>=60 & age<65 ~ 8,
    age>=65 & age<70 ~ 9,
    TRUE ~ NA_real_
  ))

#sex_dummyを利用して、交差項作成のためにfemale_dummyを用意
data2009 <- data2009 %>%
  mutate(female_dummy = case_when(
    sex == 1 ~ 0, 
    sex == 2 ~ 1,
    sex == 9 ~ NA_real_,
    TRUE     ~ NA_real_
  ))

#agegroupごとのダミー変数を作成
for(i in 1:9){
  varname <- paste0("Iagegroup_", i)
  data2009[[varname]] <- if_else(
    data2009$agegroup == i, 1, 0)
}

#femaleとageで交差列を作成
for(i in 1:9){
    varname <- paste0("fage", i)
    data2009[[varname]] <- if_else(
      data2009$female_dummy == 1 & data2009$agegroup == i, 1, 0)
  }

##回帰前のデータの保存

saveRDS(data2009, file = "D:/data_fig1/clean/cleaned_data2009")


  
  
