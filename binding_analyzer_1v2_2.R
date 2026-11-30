# get ready
rm(list=ls())
set.seed(4228) # for replication

# load packages 
pacman::p_load(tidyverse, emmeans, knitr, papaja, psych, dplyr, afex, readr)
options(knitr.kable.NA = '') # hide NA with knitr function


# install.packages("readxl")
library("readxl")

##load filelist
basedir <- "/Users/juyeoncho/Desktop/data"
setwd(basedir)
subj_file <- list.files(basedir)

##combine files 
Rawdata <- data.frame()
for (file in subj_file){
  readData <- read.csv(file) %>% select(c("Main_srchcondition","Main_srchvalidity","Main_memcondition","Main_blocks.thisRepN",
                                          "Main_srchkey.corr","Main_srchkey.rt","Main_memkey.corr","participant")) %>% 
    rename("SrchCond" = Main_srchcondition, "RT" = Main_srchkey.rt, "SrchCorr" = Main_srchkey.corr, "MemCorr" = Main_memkey.corr, 
                                                                                                                             "SrchValid" = Main_srchvalidity, "ID" = participant, "Block" = Main_blocks.thisRepN)
  Rawdata <- rbind(Rawdata, readData)
}
rm(readData)
Rawdata[,6] <- Rawdata[,6]*1000
Rawdata[,4] <- Rawdata[,4]+1
Rawdata <- subset(Rawdata, SrchValid == 1 | SrchValid == 2)

#glimpse
GlimSrchCor <- Rawdata %>% group_by(ID) %>% summarise(corr = mean(SrchCorr))
GlimMem <- Rawdata %>% group_by(ID, M) %>% summarise(corr = mean(MemCorr))
print(GlimSrchCor, n = 50)
print(GlimMem, n =50)


Rawdata %>% group_by(ID) %>% summarise(corr = mean(RT))

table(Rawdata$ID, Rawdata$SrchCond) 
table(Rawdata$ID, Rawdata$SrchValid) 

glimpseMemcorr <- ggplot(data = GlimMem, aes(x = ID, y = corr, color = ID)) + geom_point(size=5) +
  xlim(1,12) + ylim(0.65,1) + scale_color_gradient(low = "blue", high = "red") +
  labs( x = "ID" , y = "Memory Correctness", title = "Overall Memory Correctness") +
  theme(plot.title = element_text(hjust = 0.5, size=20))
glimpseMemcorr <- glimpseMemcorr + scale_x_continuous(breaks = NULL)
glimpseMemcorr 

glimpseSrchcorr <- ggplot(data = GlimSrchCor, aes(x = ID, y = corr, color = ID)) + geom_point(size=5) +
  xlim(1,12) + ylim(0.75,1) + scale_color_gradient(low = "blue", high = "red") +
  labs( x = "ID" , y = "Search Correctness", title = "Overall Search Correctness") +
  theme(plot.title = element_text(hjust = 0.5, size=20))
glimpseSrchcorr <- glimpseSrchcorr + scale_x_continuous(breaks = NULL)
glimpseSrchcorr



cRawdata <- Rawdata %>% filter(MemCorr == 1 & SrchCorr == 1)
cRawdata <- cRawdata %>% filter(RT > 200)

OverRTm <- mean(cRawdata$RT)

# trimming 3sd outlier trials
#remove outlier
cRTdata <- data.frame()
for (i in 1:21){
  RTdata <- subset(cRawdata, ID == i)  %>% filter(mean(RT)-3*sd(RT)< RT & RT < mean(RT)+3*sd(RT))
  cRTdata <- rbind(cRTdata, RTdata)
}


den1 <- ggplot(Rawdata, aes(x=RT)) + 
  geom_density() + 
  theme_bw(base_size = 18) + 
  labs(x = "Original RT") + 
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank()) 
den1



den2 <- ggplot(cRTdata, aes(x=RT)) + 
  geom_density() + 
  theme_bw(base_size = 18) + 
  labs(x = "Trimmed RT") + 
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank()) 
den2


100-100*(nrow(cRTdata)/nrow(Rawdata))

rm(den1,den2,RTdata,cRawdata)


#----------JASP-------------
#-------RT---------
DATA_RT_condi <- data.frame(cRTdata) %>% group_by(SrchCond,SrchValid,ID) %>% summarise(RT = mean(RT))
RT_Con <- matrix(DATA_RT_condi $RT,ncol=18,byrow = F)
colnames(RT_Con) <- c("CS_CC_Valid","CS_CC_Invalid","CS_UC_Valid","CS_UC_Invalid","US_CC_Valid","US_CC_Invalid" 
                      ,"US_UC_Valid","US_UC_Invalid","CS_NC_Valid","CS_NC_Invalid","NS_CC_Valid","NS_CC_Invalid"
                      ,"US_NC_Valid","US_NC_Invalid","NS_UC_Valid","NS_UC_Invalid","NS_NC_Valid","NS_NC_Invalid")

RT_validity <- data.frame(RT_Con)
RT_validity <- RT_validity %>% mutate(CS_CC = CS_CC_Invalid - CS_CC_Valid, CS_UC = CS_UC_Invalid - CS_UC_Valid, US_CC = US_CC_Invalid - US_CC_Valid,
                                      US_UC = US_UC_Invalid - US_UC_Valid, CS_NC = CS_NC_Invalid - CS_NC_Valid, NS_CC = NS_CC_Invalid - NS_CC_Valid,
                                      US_NC = US_NC_Invalid - US_NC_Valid, NS_UC = NS_UC_Invalid - NS_UC_Valid, NS_NC = NS_NC_Invalid - NS_NC_Valid)

table(cRTdata$SrchCond)
rm(DATA_RT_condi,RT_Con)

RT_twofeature <- subset(cRTdata, SrchCond == 1 | SrchCond == 2| SrchCond == 3 |SrchCond ==4) %>% 
  group_by(ID, SrchValid) %>% summarise(RT = mean(RT))
RT_onefeature <- subset(cRTdata, SrchCond == 5 | SrchCond == 6| SrchCond == 7 |SrchCond ==8) %>% 
  group_by(ID, SrchValid) %>% summarise(RT = mean(RT))
RT_nofeature <- subset(cRTdata, SrchCond == 9) %>% 
  group_by(ID, SrchValid) %>% summarise(RT = mean(RT))

RT_Twofeatures <- matrix(RT_twofeature$RT, ncol =2, byrow = T)
colnames(RT_Twofeatures) <- c("TwoV","TwoIv")
RT_Onefeature <- matrix(RT_onefeature$RT, ncol =2, byrow = T)
colnames(RT_Onefeature) <- c("OneV","OneIv")
RT_Nofeature <- matrix(RT_nofeature$RT, ncol =2, byrow = T)
colnames(RT_Nofeature) <- c("NoV","NoIv")

RT_Features <- data.frame(RT_Twofeatures)
RT_Features <- cbind(RT_Features,RT_Onefeature)
RT_Features <- cbind(RT_Features,RT_Nofeature)

RT_Features <- RT_Features %>% mutate(Two = TwoIv - TwoV, One = OneIv - OneV, No = NoIv - NoV)
RT <- cbind(RT_Features,RT_validity)
rm(RT_nofeature,RT_twofeature,RT_Nofeature,RT_onefeature,RT_Onefeature,RT_Twofeatures)

RT <- RT %>% mutate(OneRT = (OneIv+OneV)/2, NS_NC_RT = (NS_NC_Valid+NS_NC_Invalid)/2)
write.csv(RT,"RT.csv")

gRTdata <- cRTdata
gRTdata <- gRTdata[which(gRTdata$ID != 7),]

# subject-level, long format (SID/Match/Group)
gRTdataL <- gRTdata %>% group_by(SrchCond, SrchValid, ID) %>%
  summarise(RT = mean(RT)) %>%
  ungroup()

# summary table: grand mean (Match/Group)
#plot for condition x validity
gRTdataGM <- gRTdata %>% group_by(SrchCond, SrchValid) %>%
  summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
gRTdataGM <- gRTdataGM %>% mutate(CI = 1.96*SE)
gRTdataGM %>% kable()

gRTdataGM$Condition = factor(gRTdataGM$SrchCond, levels=c(1,2,3,4,5,6,7,8,9), labels=c("CS-CC","CS-UC","US-CC","US-UC","CS-NC","NS-CC","US-NC","NS-UC","NS-NC"))
gRTdataGM$Validity = factor(gRTdataGM$SrchValid, levels = c(1,2), labels = c("Valid","Invalid"))
gRTdataGM$Number = factor(gRTdataGM$SrchCond, levels = c(1,2,3,4,5,6,7,8,9), labels = c("two","two","two","two","one","one","one","one","zero"))

gRTdata$Condition = factor(gRTdata$SrchCond, levels=c(1,2,3,4,5,6,7,8,9), labels=c("CS-CC","CS-UC","US-CC","US-UC","CS-NC","NS-CC","US-NC","NS-UC","NS-NC"))
gRTdata$Validity = factor(gRTdata$SrchValid, levels = c(1,2), labels = c("Valid","Invalid"))
gRTdata$Number = factor(gRTdata$SrchCond, levels = c(1,2,3,4,5,6,7,8,9), labels = c("two","two","two","two","one","one","one","one","zero"))

gRTdataGM[17,3:7] <- gRTdataGM_NSNC[1,2:6]


gRTdataGM_others <- subset(gRTdataGM, Condition != "NS-NC")
gRTdataGM_NSNC <- gRTdata %>% group_by(SrchCond) %>%
  summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
gRTdataGM_NSNC <- subset(gRTdataGM_NSNC, SrchCond == 9) %>% mutate(CI = 1.96*SE)

gRTdataGM[17,3:7] <- gRTdataGM_NSNC[1,2:6]
gRTdataGM[18,3:7] <- gRTdataGM_NSNC[1,2:6]


#line
CxV1<- ggplot(data = gRTdataGM, aes(x = Condition, y = m, group = Validity)) + geom_point(aes(color=Validity),  size = 7) +
  geom_line(aes(color=Validity),  linetype = "dotted") + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity),  width=0.2) +
  scale_color_manual(values=c('firebrick2', 'forestgreen')) +
  xlab('Search Condition') + ylab('Search RT') +ggtitle('Search RT') +
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=25))

CxV1

#bar graph
CxV2 <- ggplot(data = gRTdataGM_others, aes(Condition,m, fill = Validity)) + geom_col(position = "dodge") +
   geom_errorbar(aes(ymin=m-CI, ymax = m+CI),  position = position_dodge(0.9),  width=0.3) +
  scale_fill_manual(values=c('indianred1','forestgreen')) + coord_cartesian(ylim = c(500,900)) +
  xlab('Search Condition') + ylab('Search RT') +ggtitle('Search RT') +
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=30))
CxV2 



# Validity Effect x Search Condition
VxSdata <- RT %>% select(CS_CC,CS_UC,US_CC,US_UC,CS_NC,NS_CC,US_NC,NS_UC)
VxSdata <- gather(VxSdata, Condition, Validity, CS_CC:NS_UC, factor_key = TRUE) %>% group_by(Condition) %>% summarise(ValidityEffect = mean(Validity))
VxS1 <- ggplot(data = VxSdata, aes(x = Condition, y = ValidityEffect, group = 1)) + geom_point(color = 'indianred1',size = 7) +
  geom_line(linetype = "dotted", color = 'indianred1')   +  xlab('Search Condition') + ylab('Validity Effect') +ggtitle('Validity Effect') +
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=30), 
        panel.background = element_rect(fill = 'white', color = 'black'), panel.grid.major = element_line(color = 'lightgrey')) 
VxS1

VxS2 <- ggplot(data = VxSdata, aes(Condition,ValidityEffect, Condition)) + geom_col(position = "dodge", aes(fill=Condition))  +
  xlab('Search Condition') + ylab('Validity Effect') +ggtitle('Validity Effect') + scale_fill_brewer(palette = "PiYG") +
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=30),
        panel.background = element_rect(fill = 'white', color = 'grey'), panel.grid.major = element_line(color = 'lightgrey'))
VxS2


# summary table Features x validity
gRTdataGM2 <- gRTdata %>% group_by(Number,Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>% ungroup()
gRTdataGM2 <- gRTdataGM2 %>% mutate(CI = 1.96*SE)
gRTdataGM2_TO <- subset(gRTdataGM2, Number != "zero")
gRTdataGM2_zero <-  gRTdata %>% group_by(Number) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>% ungroup()
gRTdataGM2_zero <- subset(gRTdataGM2_zero, Number == "zero")

gRTdataGM2[5,3:7] <- gRTdataGM_NSNC[1,2:6]
gRTdataGM2[6,3:7] <- gRTdataGM_NSNC[1,2:6]


FxV <- ggplot(data = gRTdataGM2_TO, aes(x = Number, y = m, group = Validity)) + geom_point(aes(color=Validity), size = 7) +
  geom_line(aes(color=Validity), linetype = "dotted", size= 1.4) + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity), size =1, width=0.2) +
  scale_color_manual(values=c('indianred1','mediumslateblue')) + xlab('Features') + ylab('Search RT') +ggtitle('Features Search RT') +
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=30),
        panel.background = element_rect(fill = 'white', color = 'black'), panel.grid.major = element_line(color = 'ghostwhite'))
FxV


geom_point(data=gRTdataGM2_zero, aes(x=Number, y = m))
FxV

library(ggsignif)

gRTdataGM2_poster <- subset(gRTdata, Number != "zero")
gRTdataGM2_poster$Number = factor(gRTdataGM2_poster$Number, levels=c("two","one"), labels=c("세부특징 두 개","세부특징 한 개"))
gRTdataGM2_poster$Validity = factor(gRTdataGM2_poster$Validity, levels=c("Valid","Invalid"), labels=c("타당","비타당"))
gRTdataGM2_poster <- gRTdataGM2_poster %>% group_by(Number,Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>% ungroup()
gRTdataGM2_poster <- gRTdataGM2_poster %>% mutate(CI = 1.96*SE)


gRTdataGM2_poster <- gRTdataGM2_poster %>% rename("세부특징수" = Number, "타당성" = Validity)
theme_set(theme_grey(base_family='NanumGothic'))


comparison <- subset(gRTdata, Number != "zero")
comparison$Number = factor(comparison$Number, levels=c("two","one"), labels=c("세부특징 두 개","세부특징 한 개"))
comparison$Validity = factor(comparison$Validity, levels=c("Valid","Invalid"), labels=c("타당","비타당"))
comparison <- comparison %>% group_by(ID,Number,Validity) %>% summarise(m = mean(RT)) %>% ungroup()

ano <- aov_ez(id = "ID", dv = c("m"), data = comparison,
              within = c("Number","Validity"))
anova(ano, es = "pes") %>% kable(digits = 4)

# Add p-values comparing groups
my_comparisons <- FxV_JASP 

install.packages("ggpubr")
library(ggpubr)

# Violin plots with box plots inside
p3 <- ggviolin(gRTdataGM2_poster, x = "세부특징수", y = "m", fill = "타당성",
               palette = c('indianred1','mediumslateblue'))+
  stat_compare_means(comparisons = my_comparisons, label = "p.signif")+ # Add significance levels
  stat_compare_means(label.y = 50)        # Add global the p-value 

p3

FxV_poster <-  ggplot(data = gRTdataGM2_poster, aes(x = 세부특징수, y = m, group = 타당성)) + geom_point(aes(color= 타당성), size = 7) +
  geom_line(aes(color= 타당성), linetype = "dotted", size= 1.4) + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = 타당성), size =1, width=0.2) +
  scale_color_manual(values=c('indianred1','mediumslateblue')) + xlab('세부특징 수') + ylab('탐색과제 반응시간 (ms)') +
  theme(plot.title = element_text(hjust = 0.5, size=10), axis.title = element_text(size=12), axis.text = element_text(size=10),legend.position = c(0.915,0.87),
        panel.background = element_rect(fill = 'white', color = 'black'), panel.grid.major = element_line(color = 'ghostwhite'))  
 FxV_poster


FxV_posterbar <-ggplot(data = gRTdataGM2_poster, aes(세부특징수, m, fill = 타당성)) + geom_col(position = position_dodge(0.6), width = 0.6)  +
  geom_errorbar(aes(ymin=m-CI, ymax = m+CI),  position = position_dodge(0.6),  width=0.3)  +
  scale_fill_manual(values=c('darkolivegreen3','darkorange')) + coord_cartesian(ylim = c(720,900)) +
  xlab('세부특징 수') + ylab('탐색과제 반응시간 (ms)')  +geom_line(data = gRTdataGM2_poster, aes(x = 세부특징수, y = 880, group = 2)) + 
  geom_segment(aes(x=1, y=875, xend=1, yend=880))+ geom_segment(aes(x=2, y=875, xend=2, yend=880))+
  theme(plot.title = element_text(hjust = 0.5, size=10), axis.title = element_text(size=15, face = 'bold'), axis.text = element_text(size=15),legend.position = c(0.93,0.94),
        axis.title.x = element_text(margin = margin(t = 20, r = 20, b = 10, l = 20),vjust = 2), axis.title.y = element_text(margin = margin(t = 20, r = 5, b = 20, l = 20),vjust = 5), 
        panel.background = element_rect(fill = 'white', color = 'black'), panel.grid.major = element_line(color = 'ghostwhite')) +
  annotate("text", x = 1.5, y =890, label = "*", size = 5, color = "#22292F")
FxV_posterbar

ggsave('FxV_posterbar.png')


ggplot(data = gRTdataGM_others, aes(Condition,m, fill = Validity)) + geom_col(position = "dodge") +
  geom_errorbar(aes(ymin=m-CI, ymax = m+CI),  position = position_dodge(0.9),  width=0.3) +
  scale_fill_manual(values=c('indianred1','forestgreen')) + coord_cartesian(ylim = c(500,900)) +
  xlab('Search Condition') + ylab('Search RT') +ggtitle('Search RT') +
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=30),)
  



FxV_jasp <- gRTdata %>% group_by(Number, Validity, ID) %>% filter(Number != "zero") %>% summarise(RT = mean(RT))
FxV_num <- matrix(FxV_jasp$RT,ncol=4,byrow = F)
colnames(FxV_num) <- c("Two_Valid","Two_Invalid","One_Valid","One_Invalid")
FxV_JASP <- data.frame(FxV_num)
write.csv(FxV_JASP,"FxV_JASP.csv")


#number of cue
CUxVdata <- subset(gRTdata, SrchCond == 1 |SrchCond == 2|SrchCond == 3|SrchCond == 4)
CUxVdata$Cue = factor(CUxVdata$SrchCond, levels = c(1,2,3,4), labels = c("two","one","one","zero"))
CUxVdata <- CUxVdata %>% group_by(Cue, Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
CUxVdata <- CUxVdata %>% mutate(CI = 1.96*SE) 

CUxV <- ggplot(data = CUxVdata, aes(x = Cue, y = m, group = Validity)) + geom_point(aes(color=Validity), size = 7) +
  geom_line(aes(color=Validity), linetype = "dotted") + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity), width=0.2) +
  scale_color_manual(values=c('indianred1','mediumslateblue')) + xlab('Cued Features') + ylab('Search RT') +ggtitle('Cued Features Search RT') +
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=30),
        panel.background = element_rect(fill = 'white', color = 'black'), panel.grid.major = element_line(color = 'ghostwhite'))
CUxV  

#for jasp
library(reshape2)
CuxV_jasp <- subset(gRTdata, SrchCond == 1 |SrchCond == 2|SrchCond == 3|SrchCond == 4)
CuxV_jasp$Cue = factor(CuxV_jasp$SrchCond, levels = c(1,2,3,4), labels = c("two","one","one","zero"))
CuxV_jasp <- CuxV_jasp %>% group_by(Cue, Validity, ID) %>% summarise(RT = mean(RT))
CuxV_num <- matrix(CuxV_jasp$RT,ncol=6,byrow = F)
colnames(CuxV_num) <- c("Two_Valid","Two_Invalid","One_Valid","One_Invalid","Zero_Valid","Zero_Invalid")
CuxV_JASP <- data.frame(CuxV_num)
write.csv(CuxV_JASP,"CuxV_JASP.csv")

rmanova3<-aov(RT~Cue*Validity,data=CuxV_jasp) 
summary(rmanova3)


# one feature
OxVdata <- subset(gRTdata,Number == "one")
OxVdata$Cue = factor(OxVdata$SrchCond, levels = c(5,6,7,8), labels = c("cued","cued","uncued","uncued"))
OxVdata <- OxVdata %>% group_by(Cue, Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
OxVdata <- OxVdata %>% mutate(CI = 1.96*SE) 

OxV1<- ggplot(data = OxVdata , aes(x = Cue, y = m, group = Validity)) + geom_point(aes(color=Validity),  size = 7) +
  geom_line(aes(color=Validity),  linetype = "dotted", size = 1.4) + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity),size= 1,  width=0.2) +
  scale_color_manual(values=c('indianred1','mediumslateblue')) +
  xlab('Cue') + ylab('Search RT') +ggtitle('One feature Search RT') +
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=25))

OxV1

## for jasp
OxVdata_Jasp <- subset(gRTdata,Number == "one")
OxVdata_Jasp$Cue = factor(OxVdata_Jasp$SrchCond, levels = c(5,6,7,8), labels = c("cued","cued","uncued","uncued"))
OxVdata_Jasp <- OxVdata_Jasp %>% group_by(Cue, Validity, ID) %>% summarise(RT = mean(RT))
OxV_num <- matrix(OxVdata_Jasp$RT,ncol=4,byrow = F)
colnames(OxV_num) <- c("Cue_Valid","Cue_Invalid","Uncue_Valid","Uncue_Invalid")
OxVdata_Jaspfinal <- data.frame(OxV_num)
write.csv(OxVdata_Jaspfinal,"OxVdata_Jaspfinal.csv")

rmanova4<-aov(RT~Cue*Validity,data=OxVdata_Jasp) 
summary(rmanova4)


#One feature (shape)
OxVdata2 <- subset(gRTdata,Number == "one")
OxVdata2$Cue = factor(OxVdata2$SrchCond, levels = c(5,6,7,8), labels = c("cued","cued","uncued","uncued"))

ShVdata <- subset(OxVdata2, Condition == "US-NC" | Condition== "CS-NC")
ShVdataG <- ShVdata %>% group_by(Condition, Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
ShVdataG  <- ShVdataG  %>% mutate(CI = 1.96*SE) 

ShV1<- ggplot(data = ShVdataG  , aes(x = Condition, y = m, group = Validity)) + geom_point(aes(color=Validity),  size = 7) +
  geom_line(aes(color=Validity),  linetype = "dotted", size =1.4) + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity),size= 1.4,  width=0.2) +
  scale_color_manual(values=c('indianred1','mediumslateblue')) +
  xlab('Cue') + ylab('Search RT') +ggtitle('One features Shape Search RT') +
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=25))

ShV1

ShVdata_jasp <- ShVdata %>% group_by(Condition, Validity, ID) %>% summarise(RT = mean(RT))
ShVdata_num <- matrix(ShVdata_jasp$RT,ncol=4,byrow = F)
colnames(ShVdata_num) <- c("CSNC_Valid","CSNC_Invalid","USCC_Valid","USCC_Invalid")
ShVdata_jaspfinal <- data.frame(ShVdata_num)
write.csv(ShVdata_jaspfinal,"ShVdata_jaspfinal.csv")

#one feature(color)
CVdata <- subset(OxVdata2, Condition == "NS-UC" | Condition== "NS-CC")
CVdataG <- CVdata %>% group_by(Condition, Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
CVdataG  <- CVdataG  %>% mutate(CI = 1.96*SE) 

CV1<- ggplot(data = CVdataG  , aes(x = Condition, y = m, group = Validity)) + geom_point(aes(color=Validity),  size = 7) +
  geom_line(aes(color=Validity),  linetype = "dotted", size= 1.4) + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity),size=1,  width=0.2) +
  scale_color_manual(values=c('indianred1','mediumslateblue')) +
  xlab('Cue') + ylab('Search RT') +ggtitle('Search RT') +
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=25))

CV1

CVdata_jasp <- CVdata %>% group_by(Condition, Validity, ID) %>% summarise(RT = mean(RT))
CVdata_num <- matrix(CVdata_jasp$RT,ncol=4,byrow = F)
colnames(CVdata_num) <- c("NSCC_Valid","NSCC_Invalid","NSUC_Valid","NSUC_Invalid")
CVdata_jaspfinal <- data.frame(CVdata_num)
write.csv(CVdata_jaspfinal,"CVdata_jaspfinal.csv")

#USNC & NSNC
USdata <- subset(gRTdata, Condition == "US-NC" | Condition== "NS-NC")
USdataG <- USdata %>% group_by(Condition, Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
USdataG  <- USdataG  %>% mutate(CI = 1.96*SE) 
USdataG[3,3:7] <- gRTdataGM_NSNC[1,2:6]
USdataG[4,3:7] <- gRTdataGM_NSNC[1,2:6]


US1<- ggplot(data = USdataG   , aes(x = Condition, y = m, group = Validity)) + geom_point(aes(color=Validity),  size = 7) +
  geom_line(aes(color=Validity),  linetype = "dotted") + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity),  width=0.2) +
  scale_color_manual(values=c('indianred1','mediumslateblue')) +
  xlab('Cue') + ylab('Search RT') +ggtitle('Search RT') + 
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=25))
US1

US2data <- USdata
US2data[which(US2data$Condition=="NS-NC"),]$SrchValid <- 3
US2data$Cond = factor(US2data$SrchValid, levels = c(1,2,3), labels = c("USNC_Valid","USNC_Invalid","NSNC"))
US2data <- US2data %>% group_by(Cond) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
US2data  <- US2data  %>% mutate(CI = 1.96*SE) 

US2 <- ggplot(data = US2data, aes(Cond,m, Cond)) + geom_col(position = "dodge", aes(fill=Cond), width = 0.5)  +
  xlab('Search Condition') + ylab('RT') +ggtitle('RT') + scale_fill_brewer(palette = "Accent") + coord_cartesian(ylim = c(500,900)) +
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=30))
US2

USdata_jasp <- USdata %>% group_by(Condition, Validity, ID) %>% summarise(RT = mean(RT))
USdata_num <- matrix(USdata_jasp$RT,ncol=4,byrow = F)
colnames(USdata_num) <- c("USNC_Valid","USNC_Invalid","NSNC_Valid","NSNC_Invalid")
USdata_jaspfinal <- data.frame(USdata_num)
USdata_jaspfinal <- USdata_jaspfinal %>% mutate(NSNC = (NSNC_Valid + NSNC_Invalid)/2)
write.csv(USdata_jaspfinal,"USdata_jaspfinal.csv")


# same object different object
gRTdata$Object = factor(gRTdata$SrchCond, levels = c(1,2,3,4,5,6,7,8,9), labels = c("same","complex","complex","other","no","no","no","no","no"))
OOdata <- subset(gRTdata, Object == "same" | Object == "complex" | Object == "other")
OOdataG <- OOdata %>% group_by(Object, Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
OOdataG  <- OOdataG  %>% mutate(CI = 1.96*SE) 

data001 <- OOdata %>% group_by(ID, Object, Validity) %>% summarise(RT = mean(RT))
data001_num <- matrix(data001$RT,ncol=6,byrow = T)
colnames(data001_num ) <- c("same_Valid","same_Invalid","complex_Valid","complex_Invalid","other_Valid","other_Invalid")
data001_jaspfinal <- data.frame(data001_num )
write.csv(data001_jaspfinal,"data001_jaspfinal .csv")


OO1<- ggplot(data = OOdataG  , aes(x = Object, y = m, group = Validity)) + geom_point(aes(color=Validity),  size = 7) +
  geom_line(aes(color=Validity),  linetype = "dotted", size = 1.4) + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity), size = 1,  width=0.3) +
  scale_fill_brewer(palette = "Accent") +
  xlab('Object') + ylab('Search RT') +ggtitle('Search RT') + 
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=25))
OO1

OdataG <- OOdataG 
OdataG$Object = factor(OdataG$Object, levels=c("same","complex","other"), labels=c("단서 받은 도형","혼합된 도형","단서 받지 않은 도형"))
OdataG$Validity = factor(OdataG$Validity, levels=c("Valid","Invalid"), labels=c("타당","비타당"))
OdataG <- OdataG %>% rename("조건" = Object, "타당성"=Validity)




FxV_posterbar <-ggplot(data = gRTdataGM2_poster, aes(세부특징수, m, fill = 타당성)) + geom_col(position = position_dodge(0.6), width = 0.6)  +
  geom_errorbar(aes(ymin=m-CI, ymax = m+CI),  position = position_dodge(0.6),  width=0.3, size = 1)  +
  scale_fill_manual(values=c('hotpink1','olivedrab4')) + coord_cartesian(ylim = c(750,880)) +
  xlab('세부특징 수') + ylab('탐색과제 반응시간 (ms)')  +geom_line(data = gRTdataGM2_poster, aes(x = 세부특징수, y = 870, group = 2)) + 
  geom_segment(aes(x=1, y=860, xend=1, yend=870))+ geom_segment(aes(x=2, y=860, xend=2, yend=870))+
  theme(plot.title = element_text(hjust = 0.5, size=10), axis.title = element_text(size=23, face = 'bold'), axis.text = element_text(size=20, face = 'bold'),
        axis.title.x = element_text(margin = margin(t = 20, r = 20, b = 10, l = 20),vjust = 2), axis.title.y = element_text(margin = margin(t = 20, r = 5, b = 20, l = 20),vjust = 5), 
        panel.background = element_rect(fill = 'white', color = 'black'), panel.grid.major = element_line(color = 'ghostwhite'),legend.title = element_text(size=20), legend.text = element_text(size=18),
        legend.justification=c(0.99,0.99), legend.position=c(0.99,0.99)) +
  annotate("text", x = 1.5, y =875, label = "*", size = 10, color = "#22292F")
FxV_posterbar

ggsave('FxV_posterbar.png')




OO1_poster <-ggplot(data =  OdataG, aes(조건, m, fill = 타당성)) + geom_col(position = "dodge", width = 0.6)  +
  geom_errorbar(aes(ymin=m-CI, ymax = m+CI),  position = position_dodge(0.6),  width=0.3, size = 1) +
  scale_fill_manual(values=c('hotpink1','olivedrab4')) + coord_cartesian(ylim = c(750,880)) +
  xlab('탐색과제 조건') + ylab('탐색과제 반응시간 (ms)')   + 
  theme(plot.title = element_text(hjust = 0.5, size=10), axis.title = element_text(size=23, face = 'bold'), 
        axis.text = element_text(size=20, face = 'bold'),
        axis.title.x = element_text(margin = margin(t = 20, r = 20, b = 20, l = 20),vjust = 1), axis.title.y = element_text(margin = margin(t = 20, r = 5, b = 20, l = 20),vjust = 4), 
        panel.background = element_rect(fill = 'white', color = 'black'), panel.grid.major = element_line(color = 'ghostwhite'),legend.title = element_text(size=20), legend.text = element_text(size=18),legend.justification=c(0.99,0.99), legend.position=c(0.99,0.99)) 
  
OO1_poster


ggsave('OO1_poster.png', dpi = 300)

# color dimension, cue effect (Cue, Uncue)
TCdata <- subset(gRTdata, SrchCond == 1| SrchCond ==2 | SrchCond ==3 | SrchCond ==4| SrchCond == 6 | SrchCond ==8)
TCdata$Color = factor(TCdata$SrchCond, levels = c(1,2,3,4,6,8), labels = c("Cued","Uncued","Cued","Uncued","Cued","Uncued"))
TCdata$Validity = factor(TCdata$SrchValid, levels = c(1,2), labels = c("Valid","Invalid"))
TCdata2 <- TCdata %>% group_by(ID, Color, Validity) %>% summarise(RT = mean(RT))
TCdata_num <- matrix(TCdata2$RT,ncol=4,byrow = T)
colnames(TCdata_num) <- c("Cued_Valid","Cued_Invalid","Uncued_Valid","Uncued_Invalid")
TCdata_jaspfinal <- data.frame(TCdata_num)
write.csv(TCdata_jaspfinal,"TCdata_jaspfinal.csv")

TCdataG <- TCdata %>% group_by(Color, Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
TCdataG   <-TCdataG   %>% mutate(CI = 1.96*SE) 

TCG<- ggplot(data = TCdataG   , aes(x = Color, y = m, group = Validity)) + geom_point(aes(color=Validity),  size = 7) +
  geom_line(aes(color=Validity),  linetype = "dotted", size = 1.4) + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity), size = 1,  width=0.3) +
  scale_fill_brewer(palette = "Accent") +
  xlab('Color Cue') + ylab('Search RT') +ggtitle('Search RT') + 
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=25))
TCG

#Color dimension (all condition _ cued, uncued, new)
TCAdata <- subset(gRTdata, SrchCond == 1| SrchCond ==2 | SrchCond ==3 | SrchCond ==4|SrchCond == 5| SrchCond == 6 |SrchCond ==7| SrchCond ==8)
TCAdata$Color = factor(TCAdata$SrchCond, levels = c(1,2,3,4,5,6,7,8), labels = c("Cued","Uncued","Cued","Uncued","New","Cued","New","Uncued"))
TCAdata$Validity = factor(TCAdata$SrchValid, levels = c(1,2), labels = c("Valid","Invalid"))
TCAdata2 <- TCAdata %>% group_by(ID, Color, Validity) %>% summarise(RT = mean(RT))
TCAdata_num <- matrix(TCAdata2$RT,ncol=6,byrow = T)
colnames(TCAdata_num) <- c("Cued_Valid","Cued_Invalid","Uncued_Valid","Uncued_Invalid","New_Valid","New_Invalid")
TCAdata_jaspfinal <- data.frame(TCAdata_num)
write.csv(TCAdata_jaspfinal,"TCAdata_jaspfinal.csv")

TCAdataG <- TCAdata %>% group_by(Color, Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
TCAdataG   <-TCAdataG   %>% mutate(CI = 1.96*SE) 

TCAG<- ggplot(data = TCAdataG   , aes(x = Color, y = m, group = Validity)) + geom_point(aes(color=Validity),  size = 7) +
  geom_line(aes(color=Validity),  linetype = "dotted", size = 1.4) + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity), size = 1,  width=0.3) +
  scale_fill_brewer(palette = "Accent") +
  xlab('Color Cue') + ylab('Search RT') +ggtitle('Search RT') + 
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=25))
TCAG

#Shape dimension (all condition _ cued, uncued, new)
SCAdata <- subset(gRTdata, SrchCond == 1| SrchCond ==2 | SrchCond ==3 | SrchCond ==4|SrchCond == 5| SrchCond == 6 |SrchCond ==7| SrchCond ==8)
SCAdata$Shape = factor(SCAdata$SrchCond, levels = c(1,2,3,4,5,6,7,8), labels = c("Cued","Cued","Uncued","Uncued","Cued","New","Uncued","New"))
SCAdata$Validity = factor(SCAdata$SrchValid, levels = c(1,2), labels = c("Valid","Invalid"))
SCAdata2 <- SCAdata %>% group_by(ID, Color, Validity) %>% summarise(RT = mean(RT))
SCAdata_num <- matrix(SCAdata2$RT,ncol=6,byrow = T)
colnames(SCAdata_num) <- c("Cued_Valid","Cued_Invalid","Uncued_Valid","Uncued_Invalid","New_Valid","New_Invalid")
SCAdata_jaspfinal <- data.frame(SCAdata_num)
write.csv(SCAdata_jaspfinal,"SCAdata_jaspfinal.csv")

SCAdataG <- SCAdata %>% group_by(Shape, Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
SCAdataG   <-SCAdataG   %>% mutate(CI = 1.96*SE) 

SCAG<- ggplot(data = SCAdataG   , aes(x = Shape, y = m, group = Validity)) + geom_point(aes(color=Validity),  size = 7) +
  geom_line(aes(color=Validity),  linetype = "dotted", size = 1.4) + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity), size = 1,  width=0.3) +
  scale_fill_brewer(palette = "Accent") +
  xlab('Shape Cue') + ylab('Search RT') +ggtitle('Search RT') + 
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=25))
SCAG

#Shape dimension 2 Uncued color
SUCdata <- subset(gRTdata, Condition == "CS-UC" | Condition == "US-UC" | Condition == "NS-UC")
SUCdata2 <- SUCdata %>% group_by(ID, Condition, Validity) %>% summarise(RT = mean(RT))
SUCdata_num <- matrix(SUCdata2$RT,ncol=6,byrow = T)
colnames(SUCdata_num) <- c("Cued_Valid","Cued_Invalid","Uncued_Valid","Uncued_Invalid","New_Valid","New_Invalid")
SUCdata_jaspfinal <- data.frame(SUCdata_num)
write.csv(SUCdata_jaspfinal,"SUCdata_jaspfinal.csv")

SUCdataG <- SUCdata %>% group_by(Condition, Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
SUCdataG   <-SUCdataG   %>% mutate(CI = 1.96*SE) 


SUCG<- ggplot(data = SUCdataG    , aes(x = Condition, y = m, group = Validity)) + geom_point(aes(color=Validity),  size = 7) +
  geom_line(aes(color=Validity),  linetype = "dotted", size = 1.4) + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity), size = 1.4,  width=0.2) +
  scale_color_brewer(palette = "Dark2") +
  xlab('Shape Cue') + ylab('Search RT') +ggtitle('Search RT') + 
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=25))
SUCG


# Shape dimension feature number
SFBdata <- subset(gRTdata, Condition == "CS-UC" | Condition == "US-UC" | Condition == "US-NC"| Condition == "CS-NC")
SFBdata$Shape = factor(SFBdata$SrchCond, levels = c(2,4,5,7), labels = c("Two","Two","One","One"))
SFBdata2 <- SFBdata %>% group_by(ID, Shape, Validity) %>% summarise(RT = mean(RT))
SFBdata_num <- matrix(SFBdata2$RT,ncol=4,byrow = T)
colnames(SFBdata_num) <- c("Two_Valid","Two_Invalid","One_Valid","One_Invalid")
SFBdata_jaspfinal <- data.frame(SFBdata_num)
write.csv(SFBdata_jaspfinal,"SFBdata_jaspfinal.csv")

SFBdataG <- SFBdata %>% group_by(Shape, Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
SFBdataG   <-SFBdataG   %>% mutate(CI = 1.96*SE) 


SFBG<- ggplot(data = SFBdataG     , aes(x = Shape, y = m, group = Validity)) + geom_point(aes(color=Validity),  size = 7) +
  geom_line(aes(color=Validity),  linetype = "dotted", size = 1.4) + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity), size = 1.4,  width=0.2) +
  scale_color_brewer(palette = "Dark2") +
  xlab('Shape') + ylab('Search RT') +ggtitle('Search RT') + 
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=25))
SFBG


## Color only
COdata <- subset(gRTdata, Condition == "CS-CC" | Condition == "CS-UC" | Condition == "US-CC"| Condition == "US-UC" |
                   Condition == "NS-CC" |Condition == "NS-UC")
COdata$Color = factor(COdata$SrchCond, levels = c(1,2,3,4,6,8), labels = c("Two","Two","Two","Two","Cued","Uncued"))
COdata2 <- COdata %>% group_by(ID, Color, Validity) %>% summarise(RT = mean(RT))
COdata_num <- matrix(COdata2 $RT,ncol=6,byrow = T)
colnames(COdata_num) <- c("Two_Valid","Two_Invalid","Cued_Valid","Cued_Invalid","Uncued_Valid","Uncued_Invalid")
COdata_jaspfinal <- data.frame(COdata_num)
write.csv(COdata_jaspfinal,"COdata_jaspfinal.csv")

COdataG <- COdata %>% group_by(Color, Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
COdataG   <-COdataG   %>% mutate(CI = 1.96*SE) 


COG<- ggplot(data = COdataG    , aes(x = Color, y = m, group = Validity)) + geom_point(aes(color=Validity),  size = 7) +
  geom_line(aes(color=Validity),  linetype = "dotted", size = 1.4) + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity), size = 1.4,  width=0.2) +
  scale_color_brewer(palette = "Dark2") +
  xlab('Color') + ylab('Search RT') +ggtitle('Search RT') + 
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=25))
COG


# Cue & Number compare
CONdata <- subset(gRTdata, Condition == "CS-CC" | Condition == "CS-UC" | Condition == "US-CC"| Condition == "US-UC" |
                   Condition == "NS-CC" |Condition == "NS-UC")
CONdata$Color = factor(CONdata$SrchCond, levels = c(1,2,3,4,6,8), labels = c("TwoCued","TwoUncued","TwoCued","TwoUncued","Cued","Uncued"))
CONdata2 <- CONdata %>% group_by(ID, Color, Validity) %>% summarise(RT = mean(RT))
CONdata_num <- matrix(CONdata2 $RT,ncol=8,byrow = T)
colnames(CONdata_num) <- c("TwoCued_Valid","TwoCued_Invalid","TwoUncued_Valid","TwoUncued_Invalid","Cued_Valid","Cued_Invalid","Uncued_Valid","Uncued_Invalid")
CONdata_jaspfinal <- data.frame(CONdata_num)
write.csv(CONdata_jaspfinal,"CONdata_jaspfinal.csv")

CONdataG <- CONdata %>% group_by(Color, Validity) %>% summarise(m = mean(RT), SD = sd(RT), n=n(), SE = sd(RT)/sqrt(n)) %>%
  ungroup()
CONdataG   <-CONdataG   %>% mutate(CI = 1.96*SE) 


CONG<- ggplot(data = CONdataG    , aes(x = Color, y = m, group = Validity)) + geom_point(aes(color=Validity),  size = 7) +
  geom_line(aes(color=Validity),  linetype = "dotted", size = 1.4) + geom_errorbar(aes(ymin=m-CI, ymax = m+CI, color = Validity), size = 1.4,  width=0.2) +
  scale_color_brewer(palette = "Dark2") +
  xlab('Color') + ylab('Search RT') +ggtitle('Search RT') + 
  theme(plot.title = element_text(hjust = 0.5, size=20), axis.title = element_text(size=20), axis.text = element_text(size=25))
CONG

