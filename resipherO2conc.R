# lab.lucid

# exp 1 - quarter plate looking at time taken to get into hypoxia, and also recover again. 
# Cells present in all wells. rest wells are empty. Cells already confluent. 
# cynthia-gao experiment 01
# exported as csv with raw O2, resampled in software
# No changes in oxygen consumption rate, close to zero
library(tidyverse)
library(ggplot2)

# Exp 1---------------------------
exp1<- as_tibble(read.csv ("o2exp1long.csv"))
exp1 <- exp1[-c(2,4,5,6,9,11)] # removing metadata

# exp1<- exp1 %>% 
#  mutate(Cell.Type = if_else(Cell.Type == "", "empty", Cell.Type))
# mutate cell type so that if cell type row is blank, write "empty". If there's something in it keep what was in that column


# Exp 2 ----------------------------
exp2<- as_tibble(read.csv ("o2exp2.csv"))
exp2 <- exp2[-c(2,4,5,6,9,11)] # removing metadata

#exp2<- exp2 %>% 
#  mutate(cells..all = if_else(cells..all == "", "empty", cells..all))
# mutate cell type so that if cell type row is blank, write "empty". If there's something in it keep what was in that column

# Exp 3 --------------------------
exp3 <- as_tibble(read.csv("o2exp3.csv"))
exp3<- exp3[-c(2,4,5,6,9,11)]

#exp2<- exp2 %>% 
#  mutate(Cells = if_else(Cells == "", "empty", Cells))

# Combining and plotting ----------------------------------


# exp 1
# 
# summaryexp1<- exp1 %>% 
#   filter(Exp.Time..mins.< 1200 & Exp.Time..mins.> 1080) %>%  # defining slice of time I want
#   group_by(Exp.Time..mins., Cell.Type) %>% summarise(mean = mean(value), sd= sd(value)) %>% 
#   mutate(time_zero = Exp.Time..mins.-1096) # zero time, event on lucidlab
# 
# 
# ggplot(
#   data = summaryexp1, aes(x=  time_zero, y= mean)) + 
#   geom_line(aes(colour=Cell.Type)) + 
#   geom_ribbon(
#     aes(ymin=mean-sd, ymax= mean + sd, fill = Cell.Type), alpha= 0.1) 
# 
# 
# 
# # run 2
# summaryexp2<- exp2 %>% 
#   filter(Exp.Time..mins.< 4500 & Exp.Time..mins.> 4000) %>% 
#   group_by(Exp.Time..mins., cells..all) %>% summarise(mean = mean(value), sd= sd(value))  %>% 
#   mutate(time_zero = Exp.Time..mins.-4110) # zero time, event on lucidlab
# 
# ggplot(
#     data = summaryexp2, aes(x=  time_zero, y= mean)) + 
#   geom_line(aes(colour=cells..all)) + 
#   geom_ribbon(
#     aes(ymin=mean-sd, ymax= mean + sd, fill = cells..all), alpha= 0.1) 

summaryexp3<- exp3 %>% 
  group_by(Exp.Time..mins., Cells) %>% summarise(mean = mean(value), sd= sd(value)) %>% 
  mutate(time_zero = Exp.Time..mins.-965) 

ggplot(
    data = summaryexp3, aes(x=  time_zero, y= mean)) +
  geom_line(aes(colour=Cells)) +
  geom_ribbon(
    aes(ymin=mean-sd, ymax= mean + sd, fill = Cells), alpha= 0.1)



# 1 2 3

exp1timezero<- exp1 %>%  
  mutate(time_zero = Exp.Time..mins.-1096) %>% rename(cells= Cell.Type) %>% 
  mutate(cells=recode(cells,
                      "empty"="cell-free",
                      "cells" = "cells", .default = NA_character_)) %>% drop_na() 
exp1timezero$exp = "1"

exp2timezero<- exp2 %>%  
  select(-condition) %>% 
  mutate(time_zero = Exp.Time..mins.-4110) %>% rename(cells= cells..all) %>% 
  mutate(cells=recode(cells,
                      "empty"="cell-free",
                      "cells" = "cells", .default = NA_character_)) %>% drop_na() 
exp2timezero$exp = "2"

exp3timezero<- exp3 %>% drop_na() %>% 
  select(-c(Media.change.16hr, Recovery)) %>% 
  mutate(time_zero = Exp.Time..mins.-965) %>% rename(cells= Cells) %>% 
  mutate(cells=recode(cells,
                      "cell free"="cell-free", 
                      "present"= "cells",
                      .default = NA_character_)) %>% drop_na() 
exp3timezero$exp = "3"
  


combined<- rbind(exp1timezero, exp2timezero, exp3timezero)  %>% 
#  filter(time_zero>-60 & time_zero < 2800) %>% 
  group_by(time_zero, cells) %>% 
  summarise(
  mean = mean(value), 
  sd= sd(value),
  sem  = sd / sqrt(n()))
combined$hours = combined$time_zero/60


library(ggthemes)

# o2 over 48hours
ggplot(
  data = combined, aes(x=  hours, y= mean)) + 
  geom_line(aes(colour=cells)) +
  geom_ribbon(
    aes(ymin=mean-sem, ymax= mean + sem, fill = cells), alpha= 0.5) +
  scale_y_continuous(expand= c(0,0))  + theme_clean() + labs(y= "oxygen (uM)") +
theme(
  panel.border = element_blank(),    
  legend.background = element_blank()
)


# just the wells with cells in them
ggplot(
  data = combined %>% filter(cells=="cells"), aes(x=  hours, y= mean)) + 
  geom_line(aes(colour=cells)) +
  geom_ribbon(
    aes(ymin=mean-sem, ymax= mean + sem, fill = cells), alpha= 0.5) +
  scale_y_continuous(expand= c(0,0))  + xlim(-5, 48)+
  theme_clean() + labs(y= "oxygen (uM)") +
  theme(
    panel.border = element_blank(),    
    legend.background = element_blank()
  )




# o2 purge section
ggplot(
  data = combined, aes(x=  time_zero, y= mean)) + 
  geom_line(aes(colour=cells)) +
  geom_ribbon(
    aes(ymin=mean-sem, ymax= mean + sem, fill = cells), alpha= 0.5) +
  scale_y_continuous(expand= c(0,0))  + labs(y= "oxygen (uM)") + xlim(-20, 100) +
  theme_clean() + labs(y= "oxygen (uM)") +
  theme(
    panel.border = element_blank(),    
    legend.background = element_blank()
  )




