# FB1 (20230317) -------
## Ready! -----------------------------------------------------------
# get ready
rm(list=ls())
set.seed(4228) # for replication

# load packages 
pacman::p_load(tidyverse, emmeans, knitr, papaja, psych, dplyr, afex, readr, ggpubr, rstatix, ggsci, psycho, brms,
               tidybayes)
options(knitr.kable.NA = '') # hide NA with knitr function

##load filelist
basedir <- "/Users/juyeoncho/Desktop/rdata"
basedir <- "/Users/choju/Desktop/rdata"
setwd(basedir)
subj_file <- list.files(basedir)

##combine files 
Rawdata <- data.frame()
for (file in subj_file){
  readData <- read.csv(file) %>% select(Memory_Condition, Cued_Location, Test_Location, Location_Condition,
                                        Test_Feature, Test_otherloc, Test_Condition, blocks.thisRepN, Main_memkey.corr,
                                        Main_memkey.rt, participant)
  Rawdata <- rbind(Rawdata, readData)
}
rm(readData)
Rawdata[,10] <- Rawdata[,10]*1000
Rawdata[,8] <- Rawdata[,8]+1
Rawdata <- subset(Rawdata, blocks.thisRepN == 1 | blocks.thisRepN == 2| blocks.thisRepN == 3  | blocks.thisRepN == 4)
Rawdata <- subset(Rawdata, Memory_Condition == 1 | Memory_Condition == 2)

#glimpse
print(Rawdata %>% group_by(participant) %>% summarise(corr = mean(Main_memkey.corr)), n =150)

print(Rawdata %>% group_by(participant, Location_Condition) %>% summarise(corr = mean(Main_memkey.corr)), n=150)
print(Rawdata %>% group_by(participant, Test_Condition) %>% summarise(corr = mean(Main_memkey.corr)), n=150)

Rawdata <- Rawdata %>% rename("blocks" = blocks.thisRepN, "MemCorr" = Main_memkey.corr, "MemRT" = Main_memkey.rt,
                              "ID" = participant)
hist(Rawdata$MemRT)



Corrdata <- Rawdata %>% filter(ID != 10 & ID != 42)
table(Corrdata$ID) 

Corrdata$MemCondi = factor(Corrdata$Memory_Condition, levels=c(1,2), labels=c("same", "different"))
Corrdata$Location = factor(Corrdata$Location_Condition, levels = c(1,2), labels = c("Cued","Uncued"))
Corrdata <- Corrdata %>% mutate(Condition = ifelse(Memory_Condition == 1 & Location_Condition == 1, 'C+C',
                                    ifelse(Memory_Condition == 1 & Location_Condition == 2, 'U+U',
                                                  ifelse(Memory_Condition == 2 & Location_Condition == 1 & Test_Condition == 2, 'C+U',
                                                         ifelse(Memory_Condition == 2 & Location_Condition == 1 & Test_Condition == 3, 'C+N', 
                                                                ifelse(Memory_Condition == 2 & Location_Condition == 1 & Test_Condition == 5, 'N+N', 
                                                                       ifelse(Memory_Condition == 2 & Location_Condition == 2 & Test_Condition == 1, 'U+C', 
                                                                              ifelse(Memory_Condition == 2 & Location_Condition == 2 & Test_Condition == 2, 'combined U+U',
                                                                                     ifelse(Memory_Condition == 2 & Location_Condition == 2 & Test_Condition == 3, 'U+N', 
                                                                                            ifelse(Memory_Condition == 2 & Location_Condition == 2 & Test_Condition == 5, 'N+N', 'what'))))))))))



Uncued <- Corrdata %>% filter(Location == "Uncued") %>% group_by(ID, Condition) %>% summarise(Corr = mean(MemCorr)) %>% ungroup()
Uncued <- Uncued %>% spread(key=Condition,value = Corr)
write.csv(Uncued,"Uncued.csv")

cued <- Corrdata %>% filter(Location == "Cued") %>% group_by(ID, Condition) %>% summarise(Corr = mean(MemCorr)) %>% ungroup()
cued <- cued %>% spread(key=Condition,value = Corr)
write.csv(cued,"cued.csv")



#graph
Corrdata <- Corrdata %>% mutate(Condition = ifelse(Memory_Condition == 1 & Location_Condition == 1, 'SameCued',
                                                   ifelse(Memory_Condition == 1 & Location_Condition == 2, 'SameUncued',
                                                          ifelse(Memory_Condition == 2 & Location_Condition == 1 & Test_Condition == 2, 'Uncued',
                                                                 ifelse(Memory_Condition == 2 & Location_Condition == 1 & Test_Condition == 3, 'New', 
                                                                        ifelse(Memory_Condition == 2 & Location_Condition == 1 & Test_Condition == 5, 'New + New', 
                                                                               ifelse(Memory_Condition == 2 & Location_Condition == 2 & Test_Condition == 1, 'Other-Cued + Uncued', 
                                                                                      ifelse(Memory_Condition == 2 & Location_Condition == 2 & Test_Condition == 2, 'Other-Uncued + Uncued',
                                                                                             ifelse(Memory_Condition == 2 & Location_Condition == 2 & Test_Condition == 3, 'New + Uncued', 
                                                                                                    ifelse(Memory_Condition == 2 & Location_Condition == 2 & Test_Condition == 5, 'New + New', 'what'))))))))))


# Corrdata$Feature = factor(Corrdata$Test_Feature, levels = c(1,2,3), labels = c("shape","color","both"))
# Corrdata$TestCondiUnbound = factor(Corrdata$Test_Condition, levels = c(1,2,3,5), labels = c("Cued-Feature + Uncued-Feature","Other-Uncued-Feature + Uncued-Feature",
#                                                                                     "New-Feature + Uncued-Feature","New-Feature + New-Feature"))
# Corrdata$TestCondiBound = factor(Corrdata$Test_Condition, levels = c(2,3,5), labels = c("Uncued-Feature + Cued-Feature", "New-Feature + Cued-Feature",
#                                                                                        "New-Feature + New-Feature"))

# Statistics & Graph -------
## Memory -------
### Cong -------
#### anova -----
ano_Cong <- Corrdata %>% group_by(ID, Location) %>% summarise(Corr = mean(MemCorr), sdCorr = sd(MemCorr), n=n(), SE = sd(MemCorr)/sqrt(n)) %>%
  ungroup()

ano_test_Cong <- anova_test( data = ano_Cong, dv = Corr, wid = ID, within = Location )
get_anova_table(ano_test_Cong)

pwc_Cong <- ano_Cong  %>%   pairwise_t_test(Corr ~ Location, paired = TRUE, p.adjust.method = "bonferroni") 
pwc_Cong

pwc_Cong <- pwc_Cong %>% add_xy_position(x = "Location")
Cong_violinplot <- ggviolin(ano_Cong, x="Location", y = "Corr", fill = "Location", palette = "jco", position = position_dodge(0.8),
                          draw_quantiles = 0.5, xlab="test location") + ylab('Accuracy')+
  theme(plot.title = element_text(hjust = 0.5, size=20, face = 'bold'), axis.title = element_text(size=15, face = "bold"), axis.text = element_text(size=10, face = "bold"),
        legend.position = "top", legend.text = element_text(size = 10, face="bold"),legend.title = element_text(size=10, face = "bold"))
Cong_violinplot 


Congboxplot <- ggbarplot(ano_Cong, x="Location", y = "Corr", fill = "Location", add = "mean_ci",
                         palette = "jco", position = position_dodge(0.9), width = 0.9, xlab="test stimuli location"
                        ) + stat_pvalue_manual(pwc_Cong, tip.length = 0, hide.ns = TRUE) + 
  labs( subtitle = get_test_label(ano_test_Cong, detailed = FALSE), caption = get_pwc_label(pwc_Cong))
Congboxplot


### Test_condition in unbound-------
#### anova -------
ano_TC <- subset(Corrdata, Location_Condition == 2)
ano_TC <- ano_TC %>% filter(MemCondi != "same")
ano_TC <- ano_TC %>% group_by(ID, Condition) %>% summarise(Corr = mean(MemCorr), sdCorr = sd(MemCorr), n=n(), SE = sd(MemCorr)/sqrt(n)) %>%
  ungroup()

ano_test_TC <- anova_test(
  data = ano_TC, dv = Corr, wid = ID, within = Condition
)
get_anova_table(ano_test_TC)


pwc_TC <- ano_TC %>%  pairwise_t_test(Corr ~ Condition, paired = TRUE, p.adjust.method = "bonferroni") 
pwc_TC


a_comparisons <- list(c("cued","uncued"),c("cued","halfnew"),c("cued","completelynew"),c("uncued","completelynew"),
                      c("uncued","halfnew"),c("uncued","completelynew")) 


levels(ano_TC$Condition) <- gsub(" ", "\n", levels(ano_TC$Condition))
pwc_TC <- pwc_TC %>% add_xy_position(x = "Condition")
TC_violinplot <- ggviolin(ano_TC, x="Condition", y = "Corr", fill = "Condition", palette = "jco", position = position_dodge(0.8),
                            draw_quantiles = 0.5, xlab = "Uncued Location") + stat_pvalue_manual(pwc_TC, tip.length = 0, hide.ns = TRUE) + 
  labs( subtitle = get_test_label(ano_test_TC , detailed = TRUE), caption = get_pwc_label(pwc_TC))
TC_violinplot


TCboxplot <- ggbarplot(ano_TC, x="Condition", y = "Corr", fill = "Condition", add = "mean_ci",
                         palette = "jco", position = position_dodge(0.9), width = 0.9,
                       xlab = "Uncued Location") + stat_pvalue_manual(pwc_TC, tip.length = 0, hide.ns = TRUE) + 
  labs( subtitle = get_test_label(ano_test_TC , detailed = FALSE), caption = get_pwc_label(pwc_TC))
TCboxplot


TCboxplot2 <- ggbarplot(ano_TC, x="Condition", y = "Corr", fill = "Condition", add = "mean_ci",
                       palette = "jco", position = position_dodge(0.9), width = 0.9, ylim = c(0.5,1)
                       , xlab = "Uncued Location", order = c("Other-Uncued + Uncued", "Other-Cued + Uncued",
                                                             "New + Uncued", "New + New")) + ylab('Accuracy')+
  theme(plot.title = element_text(hjust = 0.5, size=20, face = 'bold'), axis.title = element_text(size=15, face = "bold"), axis.text = element_text(size=10, face = "bold"),
        legend.position = "top", legend.text = element_text(size = 10, face="bold"),legend.title = element_text(size=10, face = "bold"))
TCboxplot2

#### anova (error) -------
ano_TC_error <- subset(Corrdata, Location_Condition == 2)
ano_TC_error <- ano_TC_error %>% filter(MemCondi != "same")
ano_TC_error <- ano_TC_error %>% group_by(ID, Condition) %>% summarise(Corr = mean(MemCorr), sdCorr = sd(MemCorr), n=n(), SE = sd(MemCorr)/sqrt(n)) %>%
  ungroup()
ano_TC_error <- ano_TC_error %>% mutate(Error = 1 - Corr )

ano_test_TC_error <- anova_test(
  data = ano_TC_error, dv = Error, wid = ID, within = Condition
)
get_anova_table(ano_test_TC_error)


pwc_TC_error <- ano_TC_error %>%  pairwise_t_test(Error ~ Condition, paired = TRUE, p.adjust.method = "bonferroni") 
pwc_TC_error

levels(ano_TC_error$Condition) <- gsub("+", "\n", levels(ano_TC_error$Condition))

pwc_TC_error <- pwc_TCB_error %>% add_xy_position(x = "Condition")


TCboxplot2_error <- ggbarplot(ano_TC_error, x="Condition", y = "Error", fill = "Condition", add = "mean_ci",
                               palette = "jco", position = position_dodge(0.9), width = 0.9, xlab = "Uncued Location", order = c("Other-Uncued + Uncued", "Other-Cued + Uncued",
                                                                                                                                                 "New + Uncued", "New + New")) + ylab('Error')+
  theme(plot.title = element_text(hjust = 0.5, size=20, face = 'bold'), axis.title = element_text(size=15, face = "bold"), axis.text = element_text(size=10, face = "bold"),
        legend.position = "top", legend.text = element_text(size = 10, face="bold"),legend.title = element_text(size=10, face = "bold"))
TCboxplot2_error





### Test_condition in bound-------
#### anova -------
ano_TCB <- subset(Corrdata, Location_Condition == 1)
ano_TCB <- ano_TCB %>% filter(MemCondi != "same")
ano_TCB <- ano_TCB %>% group_by(ID, Condition) %>% summarise(Corr = mean(MemCorr), sdCorr = sd(MemCorr), n=n(), SE = sd(MemCorr)/sqrt(n)) %>%
  ungroup()

ano_test_TCB <- anova_test(
  data = ano_TCB, dv = Corr, wid = ID, within = Condition
)
get_anova_table(ano_test_TCB)


pwc_TCB <- ano_TCB %>%  pairwise_t_test(Corr ~ Condition, paired = TRUE, p.adjust.method = "bonferroni") 
pwc_TCB

levels(ano_TCB$Condition) <- gsub(" ", "\n", levels(ano_TCB$Condition))

pwc_TCB <- pwc_TCB %>% add_xy_position(x = "Condition")


TCBboxplot2 <- ggbarplot(ano_TCB, x="Condition", y = "Corr", fill = "Condition", add = "mean_ci",
                        palette = "jco", position = position_dodge(0.9), width = 0.9, ylim = c(0.5,1), xlab = "condition in cued location", order = c('Cued + Cued', 'Other-Uncued + Cued', 'New + Cued', 'New + New')) + ylab('Accuracy')+
  theme(plot.title = element_text(hjust = 0.5, size=20, face = 'bold'), axis.title = element_text(size=15, face = "bold"), axis.text = element_text(size=10, face = "bold"),
        legend.position = "top", legend.text = element_text(size = 10, face="bold"),legend.title = element_text(size=10, face = "bold"))
TCBboxplot2

#### anova (error) -------
ano_TCB_error <- subset(Corrdata, Location_Condition == 1)
ano_TCB_error <- ano_TCB_error %>% filter(MemCondi != "same")
ano_TCB_error <- ano_TCB_error %>% group_by(ID, Condition) %>% summarise(Corr = mean(MemCorr), sdCorr = sd(MemCorr), n=n(), SE = sd(MemCorr)/sqrt(n)) %>%
  ungroup()
ano_TCB_error <- ano_TCB_error %>% mutate(Error = 1 - Corr )

ano_test_TCB_error <- anova_test(
  data = ano_TCB_error, dv = Error, wid = ID, within = Condition
)
get_anova_table(ano_test_TCB_error)


pwc_TCB_error <- ano_TCB_error %>%  pairwise_t_test(Error ~ Condition, paired = TRUE, p.adjust.method = "bonferroni") 
pwc_TCB_error

levels(ano_TCB_error$Condition) <- gsub(" ", "\n", levels(ano_TCB_error$Condition))

pwc_TCB_error <- pwc_TCB_error %>% add_xy_position(x = "Condition")


TCBboxplot2_error <- ggbarplot(ano_TCB_error, x="Condition", y = "Error", fill = "Condition", add = "mean_ci",
                         palette = "jco", position = position_dodge(0.9), width = 0.9, xlab = "Cued Location", ylim =c(0,0.2) ,order = c('Cued + Cued', 'Other-Uncued + Cued', 'New + Cued', 'New + New')) + ylab('Error')+
  theme(plot.title = element_text(hjust = 0.5, size=20, face = 'bold'), axis.title = element_text(size=15, face = "bold"), axis.text = element_text(size=10, face = "bold"),
        legend.position = "top", legend.text = element_text(size = 10, face="bold"),legend.title = element_text(size=10, face = "bold"))
TCBboxplot2_error




jasp_TCB <- ano_TCB %>% group_by(ID, Condition) %>% summarise(Corr = mean(Corr)) %>% ungroup()
jasp_TCB <- jasp_TCB %>% spread(key = Condition, value= Corr)

write.csv(jasp_TCB,"jasp_TCB.csv")


# feature
ano_FC <- subset(Corrdata, Memory_Condition == 2) %>% group_by(ID, Cong, Feature) %>% summarise(Corr = mean(MemCorr), sdCorr = sd(MemCorr), n=n(), SE = sd(MemCorr)/sqrt(n)) %>%
  ungroup()

ano_test_FC <- anova_test( data = ano_FC, dv = Corr, wid = ID, within = c(Cong, Feature) )
get_anova_table(ano_test_FC)

pwc_FC1 <- ano_FC  %>%   pairwise_t_test(Corr ~ Cong, paired = TRUE, p.adjust.method = "bonferroni") 
pwc_FC1

pwc_FC2 <- ano_FC  %>%   pairwise_t_test(Corr ~ Feature, paired = TRUE, p.adjust.method = "bonferroni") 
pwc_FC2

my_comparisons <- list(c("shape","color"),c("color","both"),c("shape","both"))

pwc_FC1 <- pwc_FC1 %>% add_xy_position(x = "Cong")
pwc_FC2 <- pwc_FC2 %>% add_xy_position(x = "Feature")
FC_violinplot <- ggviolin(ano_FC, x="Feature", y = "Corr", fill = "Feature", palette = "jco", 
                          add = "boxplot", add.params = list(fill = "white"),
                          position = position_dodge(0.8), 
                          draw_quantiles = 0.5, xlab="test feature") + 
  stat_compare_means(comparisons = my_comparisons, label = "p.signif")
FC_violinplot


FCboxplot <- ggbarplot(ano_FC, x="Feature", y = "Corr", fill = "Feature", add = "mean_ci",
                         palette = "jco", position = position_dodge(0.9), width = 0.9, xlab="Change feature in the location"
) + stat_compare_means(comparisons = my_comparisons, label = "p.signif") 

FCboxplot

FCboxplot2 <- ggbarplot(ano_FC, x="Cong", y = "Corr", fill = "Feature", add = "mean_ci",
                       palette = "jco", position = position_dodge(0.9), width = 0.9, xlab="test stimuli"
)  

FCboxplot2


#dprime
data_MD <- Corrdata %>% select(Memory_Condition,Location_Condition,ID,MemCorr,Test_Condition, Condition)
data_MD <- data_MD %>% mutate(dprime = ifelse(Memory_Condition == 1 & MemCorr == 1, 'CR',
                                              ifelse(Memory_Condition == 1 & MemCorr == 0, 'FA',
                                                     ifelse(Memory_Condition == 2 & MemCorr == 1, 'HIT',
                                                            ifelse(Memory_Condition == 2 & MemCorr == 0, 'MISS','what')))))
data_MD <- data_MD %>% mutate(be_Condition = ifelse(Memory_Condition == 1 & Location_Condition == 1, 'SameCued',
                                                   ifelse(Memory_Condition == 1 & Location_Condition == 2, 'SameUncued',
                                                          ifelse(Memory_Condition == 2 & Location_Condition == 1 & Test_Condition == 2, 'Uncued',
                                                                 ifelse(Memory_Condition == 2 & Location_Condition == 1 & Test_Condition == 3, 'New', 
                                                                        ifelse(Memory_Condition == 2 & Location_Condition == 1 & Test_Condition == 5, 'New + New', 
                                                                               ifelse(Memory_Condition == 2 & Location_Condition == 2 & Test_Condition == 1, 'Other-Cued + Uncued', 
                                                                                      ifelse(Memory_Condition == 2 & Location_Condition == 2 & Test_Condition == 2, 'Other-Uncued + Uncued',
                                                                                             ifelse(Memory_Condition == 2 & Location_Condition == 2 & Test_Condition == 3, 'New + Uncued', 
                                                                                                    ifelse(Memory_Condition == 2 & Location_Condition == 2 & Test_Condition == 5, 'New + New', 'what'))))))))))


#cued location
#CU
C_CU <- data_MD %>% filter(Location_Condition == 1) 
C_CU <- C_CU %>% filter(Condition == "C+U" | Memory_Condition ==1) %>% group_by(ID) %>% count(dprime)
C_CU <- C_CU %>% spread(key=dprime, value = n)
C_CU[is.na(C_CU)] = 0
CCU_signal <- psycho::dprime(n_hit = C_CU$HIT, n_fa = C_CU$FA, n_miss = C_CU$MISS, n_cr = C_CU$CR,
                             n_targets = C_CU$HIT+C_CU$MISS, n_distractors = C_CU$FA+C_CU$CR, adjusted = TRUE)
ano_CCU <- data.frame()
ano_CCU <- cbind(C_CU, CCU_signal)
CCU_dprime <- ano_CCU %>% summarise(CCU_dprime = mean(dprime))
#CN
C_CN <- data_MD %>% filter(Location_Condition == 1) 
C_CN <- C_CN %>% filter(Condition == "C+N" | Memory_Condition ==1) %>% group_by(ID) %>% count(dprime)
C_CN <- C_CN %>% spread(key=dprime, value = n)
C_CN[is.na(C_CN)] = 0
C_CN_signal <- psycho::dprime(n_hit = C_CN$HIT, n_fa = C_CN$FA, n_miss = C_CN$MISS, n_cr = C_CN$CR,
                             n_targets = C_CN$HIT+C_CN$MISS, n_distractors = C_CN$FA+C_CN$CR, adjusted = TRUE)
ano_CCN <- data.frame()
ano_CCN <- cbind(C_CN, C_CN_signal)
CCN_dprime <- ano_CCN %>% summarise(CCN_dprime = mean(dprime))
#NN
C_NN <- data_MD %>% filter(Location_Condition == 1) 
C_NN <- C_NN %>% filter(Condition == "N+N" | Memory_Condition ==1) %>% group_by(ID) %>% count(dprime)
C_NN <- C_NN %>% spread(key=dprime, value = n)
C_NN[is.na(C_NN)] = 0
C_NN_signal <- psycho::dprime(n_hit = C_NN$HIT, n_fa = C_NN$FA, n_miss = C_NN$MISS, n_cr = C_NN$CR,
                              n_targets = C_NN$HIT+C_NN$MISS, n_distractors = C_NN$FA+C_NN$CR, adjusted = TRUE)
ano_CNN <- data.frame()
ano_CNN <- cbind(C_NN, C_NN_signal)
CNN_dprime <- ano_CNN %>% summarise(CNN_dprime = mean(dprime))

Cued_dprime <- data.frame()
Cued_dprime <- cbind(CCU_dprime,CCN_dprime,CNN_dprime)
write.csv(Cued_dprime, "Cued_dprime.csv")



#Uncued
#UU
UUU <- data_MD %>% filter(Location_Condition == 2) 
UUU <- UUU %>% filter(Condition == "U+U" | Memory_Condition ==1) %>% group_by(ID) %>% count(dprime)
UUU <- UUU %>% spread(key=dprime, value = n)
UUU[is.na(UUU)] = 0
UUU_signal <- psycho::dprime(n_hit = UUU$HIT, n_fa = UUU$FA, n_miss = UUU$MISS, n_cr = UUU$CR,
                             n_targets = UUU$HIT + UUU$MISS, n_distractors = UUU$FA+ UUU$CR, adjusted = TRUE)
ano_UUU <- data.frame()
ano_UUU <- cbind(UUU, UUU_signal)
UUU_dprime <- ano_UUU %>% summarise(UUU_dprime = mean(dprime))
#UC
UCU <- data_MD %>% filter(Location_Condition == 2) 
UCU <- UCU %>% filter(Condition == "U+C" | Memory_Condition ==1) %>% group_by(ID) %>% count(dprime)
UCU <- UCU %>% spread(key=dprime, value = n)
UCU[is.na(UCU)] = 0
UCU_signal <- psycho::dprime(n_hit = UCU$HIT, n_fa = UCU$FA, n_miss = UCU$MISS, n_cr = UCU$CR,
                             n_targets = UCU$HIT + UCU$MISS, n_distractors = UCU$FA+ UCU$CR, adjusted = TRUE)
ano_UCU <- data.frame()
ano_UCU <- cbind(UCU, UCU_signal)
UCU_dprime <- ano_UCU %>% summarise(UCU_dprime = mean(dprime))
#UN
UNU <- data_MD %>% filter(Location_Condition == 2) 
UNU <- UNU %>% filter(Condition == "U+N" | Memory_Condition ==1) %>% group_by(ID) %>% count(dprime)
UNU <- UNU %>% spread(key=dprime, value = n)
UNU[is.na(UNU)] = 0
UNU_signal <- psycho::dprime(n_hit = UNU$HIT, n_fa = UNU$FA, n_miss = UNU$MISS, n_cr = UNU$CR,
                             n_targets = UNU$HIT + UNU$MISS, n_distractors = UNU$FA+ UNU$CR, adjusted = TRUE)
ano_UNU <- data.frame()
ano_UNU <- cbind(UNU, UNU_signal)
UNU_dprime <- ano_UNU %>% summarise(UNU_dprime = mean(dprime))
#NN
UNN <- data_MD %>% filter(Location_Condition == 2) 
UNN <- UNN %>% filter(Condition == "N+N" | Memory_Condition ==1) %>% group_by(ID) %>% count(dprime)
UNN <- UNN %>% spread(key=dprime, value = n)
UNN[is.na(UNN)] = 0
UNN_signal <- psycho::dprime(n_hit = UNN$HIT, n_fa = UNN$FA, n_miss = UNN$MISS, n_cr = UNN$CR,
                             n_targets = UNN$HIT + UNN$MISS, n_distractors = UNN$FA+ UNN$CR, adjusted = TRUE)
ano_UNN <- data.frame()
ano_UNN <- cbind(UNN, UNN_signal)
UNN_dprime <- ano_UNN %>% summarise(UNN_dprime = mean(dprime))


Uncued_dprime <- data.frame()
Uncued_dprime <- cbind(UUU_dprime, UCU_dprime, UNU_dprime, UNN_dprime)
write.csv(Uncued_dprime, "Uncued_dprime.csv")


clean_MD <- data_MD %>% group_by(ID,Location_Condition) %>% count(dprime)
clean_MD <- clean_MD %>% spread(key=dprime,value = n)
clean_MD[is.na(clean_MD)] = 0
signal <- psycho::dprime(n_hit = clean_MD$HIT, n_fa = clean_MD$FA, n_miss = clean_MD$MISS, n_cr = clean_MD$CR,
                           n_targets = clean_MD$HIT+clean_MD$MISS, n_distractors = clean_MD$FA+clean_MD$CR, adjusted = TRUE)
ano_MD <- data.frame()
ano_MD <- cbind(clean_MD,signal)  %>% convert_as_factor(ID, Location_Condition) %>% ungroup()
rm(signal,clean_MD)

ano_MD$Location = factor(ano_MD$Location_Condition, levels = c(1,2), labels = c("Cued","Uncued"))

a <- ano_MD %>% group_by(ID, Location) %>% select("dprime") 
a %>% group_by(Location) %>% summarise(mean = mean(dprime), sd = sd(dprime))

ano_test_MD <- anova_test(data = ano_MD, dv = dprime, wid = ID, within = Location)
get_anova_table(ano_test_MD)

pwc_MD <- ano_MD  %>%   pairwise_t_test(dprime ~ Location, paired = TRUE, p.adjust.method = "bonferroni") 
pwc_MD

ano_MD %>% group_by(Location) %>% summarise(dprime = mean(dprime), sd = sd(dprime))

unbound_MD <- data_MD %>% group_by(ID,TestCondi) %>% count(dprime)
unbound_MD <- unbound_MD %>% spread(key=dprime,value = n)
unbound_MD[is.na(unbound_MD)] = 0
signal_unbound <- psycho::dprime(n_hit = unbound_MD$HIT, n_fa = unbound_MD$FA, n_miss = unbound_MD$MISS, n_cr = unbound_MD$CR,
                         n_targets = unbound_MD$HIT+unbound_MD$MISS, n_distractors = unbound_MD$FA+unbound_MD$CR, adjusted = TRUE)
ano_MD_unbound <- data.frame()
ano_MD_unbound <- cbind(unbound_MD ,signal_unbound)  %>% convert_as_factor(ID, TestCondi) %>% ungroup()
rm(signal,clean_MD)

ano_MD_unbound$TestCondiUnbound = factor(ano_MD_unbound$Test_Condition, levels = c(1,2,3,5), labels = c("Cued-Feature + Uncued-Feature","Other-Uncued-Feature + Uncued-Feature",
                                                                                                        "New-Feature + Uncued-Feature","New-Feature + New-Feature"))


ano_test_MD_unboud <- anova_test(data = ano_MD_unbound, dv = dprime, wid = ID, within = TestCondi)
get_anova_table(ano_test_MD_unboud)

pwc_MD_unbound <- ano_MD_unbound  %>%   pairwise_t_test(dprime ~ TestCondi, paired = TRUE, p.adjust.method = "bonferroni") 
pwc_MD_unbound



MD_Unbound_violinplot <- ggviolin(ano_MD_unbound, x="TestCondi", y = "dprime", fill  = "TestCondi", palette = "jco", position = position_dodge(0.8),
                          font.x = "bold", font.y = "bold", font.title = "bold", legend.title = "Memory Stimuli in uncued location",
                          add = "boxplot", xlab = "Memory stimuli",xlab.font = "bold", ylab.font = "bold",
                          add.params = list(fill="white"))+
  stat_pvalue_manual(pwc_MD_unbound, tip.length = 0, y.position = 5 ,hide.ns = TRUE)
MD_Unbound_violinplot



MD_violinplot <- ggviolin(ano_MD, x="Location", y = "dprime", fill  = "Location", palette = "jco", position = position_dodge(0.8),
                          font.x = "bold", font.y = "bold", font.title = "bold", legend.title = "test location",
                          add = "boxplot", xlab = "test location",xlab.font = "bold", ylab.font = "bold",
                          add.params = list(fill="white")) + ylab('dprime')+
  theme(plot.title = element_text(hjust = 0.5, size=20, face = 'bold'), axis.title = element_text(size=15, face = "bold"), axis.text = element_text(size=10, face = "bold"),
        legend.position = "top", legend.text = element_text(size = 10, face="bold"),legend.title = element_text(size=10, face = "bold"))
MD_violinplot


##### arrange --------
a1 <- ggbarplot(ano_Cong, x = "Location", y = "Corr", fill = "Location", palette = "jco", 
                position = position_dodge(0.1), width = 0.5, add = "mean_ci",ylim = c(0.7,0.9)) + xlab('Test Location') + ylab('Proportion Correct')+
  theme(plot.title = element_text(hjust = 0.5, size=20, face = 'bold'), axis.title = element_text(size=15, face = "bold"), axis.text = element_text(size=14, face = "bold"),
        legend.position = "none") 
a1

a2 <- ggviolin(ano_MD, x = "Location", y = "dprime", fill = "Location", palette = "jco", position = position_dodge(0.9), width = 0.9, add = "boxplot", add.params = list(fill="white"))  + 
  xlab('Test Location') + ylab("Sensitivity (d')") +
  theme(plot.title = element_text(hjust = 0.5, size=20, face = 'bold'), axis.title = element_text(size=15, face = "bold"), axis.text = element_text(size=14, face = "bold"),
        legend.position = "none") 
a2


a3 <- ggbarplot(ano_TCB, x = "Condition", y = "Corr", fill =  "Condition", palette = "jco", position = position_dodge(0.9), width = 0.5, 
                add = "mean_ci",ylim = c(0.7,1.0), legend.title = "Memory Condition", order = c("Other-Uncued + Cued",
                                                                                                "New + Cued", "New + New")) + xlab('Test Stimuli in the Cued Location') + ylab('Proportion Correct') + 
  theme(plot.title = element_text(hjust = 0.5, size=20, face = 'bold'), axis.title = element_text(size=15, face = "bold"), axis.text = element_text(size=14, face = "bold"),
       legend.position = "none", axis.text.x = element_text(vjust = 1))
a3



a4 <-  ggbarplot(ano_TC, x="Condition", y = "Corr", fill  = "Condition", palette = "jco", position = position_dodge(0.9), 
                 font.x = "bold", font.y = "bold", font.title = "bold", add = "mean_ci", ylim = c(0.7,1.0),
                 xlab = "Test Stimuli in the Uncued Location", ylab= "Proportion Correct",  order = c("Other-Uncued + Uncued", "Other-Cued + Uncued", "New + Uncued", "New + New"), 
                 xlab.font = "bold", ylab.font = "bold") + theme(plot.title = element_text(hjust = 0.5, size=20, face = 'bold'), axis.title = element_text(size=15, face = "bold"),  
                                                                 axis.text = element_text(size = 14, face = "bold"), legend.position = "none", axis.text.x = element_text(vjust = 1)) 
a4



a5 <- ggarrange(a1,a2,a3,a4,
                labels = c("A","B","C","D"),
                ncol = 2, nrow =2)

a5

ggsave('exp2result.png')




# RT
RT <- Corrdata %>% filter(MemCorr == 1)  %>% select(ID,Location,MemRT) %>% ungroup()
RT <- RT %>% filter(MemRT > 200)
RT <- RT %>% group_by(ID, Location) %>% summarise(RT = mean(MemRT)) %>% convert_as_factor(Location) %>% ungroup()
ggbarplot(RT, x = "Location", y = "RT", fill = "Location", add = "mean_ci")

aov_RT <- aov(RT~factor(Location) + Error(factor(ID)), data = RT)
summary(aov_RT, digits = 2) 
with(RT, pairwise.t.test(RT,Location, paired = T, p.adjust.method = "bonferroni"))
RT_jasp <- RT %>% spread(key = Location, value = RT)
write.csv(RT_jasp, "Rt.csv")

RT_diff <- Corrdata %>% filter(MemCorr == 1 & MemCondi == "different")
RT_diff <- RT_diff %>% group_by(ID, Location, Condition)  %>% summarise(RT = mean(MemRT)) %>% ungroup()
rt_diff_cue <- RT_diff %>% filter(Location == "Cued")
rt_diff_uncue <- RT_diff %>% filter(Location == "Uncued")
ggbarplot(rt_diff_cue, x = "Condition", y = "RT", fill = "Condition", add = "mean_ci")
ggbarplot(rt_diff_uncue, x = "Condition", y = "RT", fill = "Condition", add = "mean_ci")
