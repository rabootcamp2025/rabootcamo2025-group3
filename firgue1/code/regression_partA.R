#libraryの読み込み
library(tidyverse)

#データの読み込み
data2009 <- readRDS("D:/data_fig1/clean/cleaned_data2009")

#Annual Minimum Wage: $2009 values (1/2 * 2009 minwage*full time/ full year hours) 
min09 <- 0.5 * 7.25 * 35 * 40

##回帰用データの抽出
data2009_partA <- data2009 %>% 
  filter(army_dummy == 0) %>% 
  filter(fulltime_fullyear_dummy == 1) %>% 
  filter(incwbf09 >= min09) %>% 
  filter(race_dummy == 1) %>% 
  filter(bpl <= 99) %>% 
  filter(educd >= 101)

##回帰分析
library(estimatr)
model <- lm_robust(log(incwbf09) ~ female_dummy + Iagegroup_2 + Iagegroup_3 + Iagegroup_4 + Iagegroup_5 + Iagegroup_6 + Iagegroup_7 +  Iagegroup_8 + Iagegroup_9 + 
              fage2 + fage3 + fage4 + fage5 + fage6 + fage7 + fage8 + fage9 ,
              data = data2009_partA, weights = perwt)

summary(model)

