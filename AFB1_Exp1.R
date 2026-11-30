# AFB1_20231117
# Ready!
# get ready
rm(list=ls())
set.seed(4228) # for replication

# load packages 
pacman::p_load(tidyverse, emmeans, knitr, papaja, psych, dplyr, afex, readr, ggpubr, rstatix, ggsci, psycho,
               rstanarm, bayestestR, brms, glmm, trimr, sysfonts, showtext, pROC, randomForest)
options(knitr.kable.NA = '') # hide NA with knitr function

#load filelist
basedir <- "/Users/juyeonjoe/Desktop/rdata"
basedir <- "C:/Users/juyeo/OneDrive/바탕 화면/rdata"
setwd(basedir)
subj_file <- list.files(basedir)

#combine files 
Rawdata <- data.frame()
for (file in subj_file){
  readData <- read.csv(file) %>% select(c("participant","Ans","Cue","Cond","Type","key_main_test.corr","key_main_test.rt",
                                          "blocks.thisRepN","key_main_test.keys"))
  Rawdata <- rbind(Rawdata, readData)
}
rm(readData)

Rawdata[,7] <- Rawdata[,7]*1000 
Rawdata <- Rawdata %>% filter(Ans == 1 | Ans == 2) %>% rename("ID" = participant, "Corr" = key_main_test.corr,
                                                              "RT" = key_main_test.rt, "Block" = blocks.thisRepN)
Rawdata$CueCond = factor(Rawdata$Cue, levels=c(1,2,3,4,5,6), 
                         labels=c("Unilateral","Unilateral","Bilateral", "Bilateral",
                                  "Bilateral","Bilateral"))
Rawdata$CueType = factor(Rawdata$Cue, levels=c(1,2,3,4,5,6), 
                         labels=c("Unilateral","Unilateral","Bilateral", "Bilateral",
                                  "Diagonal","Diagonal"))
Rawdata$TestCond = factor(Rawdata$Cond, levels=c(1,2,3,4,5,6,7), 
                          labels=c("CC","CU","UU","CN","UN","NN","Same"))
Rawdata <- Rawdata %>% mutate(TestCue = ifelse(Ans == 1 & Type == 1, 'Cued',
                                              ifelse(Ans == 1 & Type == 2, 'Uncued',
                                                     ifelse(Ans == 2 & Cond == 1, 'Cued',
                                                            ifelse(Ans == 2 & Cond == 2, 'Combined',
                                                                   ifelse(Ans ==2 & Cond == 3, 'Uncued',
                                                                          ifelse(Ans == 2 & Cond == 4, 'Cued',
                                                                                 ifelse(Ans == 2 & Cond == 5, 'Uncued',
                                                                                        ifelse(Ans == 2 & Cond == 6, 'New', 'what')))))))))

Rawdata <- Rawdata %>% mutate(Number = ifelse(Cond == 1, 'Two',
                                              ifelse(Cond == 2, 'Two',
                                                     ifelse(Cond == 3, 'Two',
                                                            ifelse(Cond == 4, 'One',
                                                                   ifelse(Cond == 5, 'One',
                                                                          ifelse(Cond == 6, 'Zero',
                                                                                 ifelse(Cond == 7, 'Two', 'what'))))))))

Rawdata <- Rawdata %>% mutate(Resp = ifelse(key_main_test.keys == "s",1,
                                            ifelse(key_main_test.keys == "k", 0, "what")))
Rawdata$Resp <- as.numeric(Rawdata$Resp)
print(Rawdata %>% group_by(ID) %>% summarise(mean(Corr)), n =100)
print(Rawdata %>% group_by(ID) %>% filter(Ans == 2) %>% summarise(mean(Corr)), n =100)
print(Rawdata %>% group_by(ID) %>% filter(Ans == 1) %>% summarise(mean(Corr)), n =100)
mean(Rawdata$Corr)

Cut_meanAccuracy <- Rawdata %>% group_by(ID) %>% summarise(Corr = mean(Corr)) %>% ungroup()
print(Cut_meanAccuracy %>% filter(Corr < 0.60))

Rawdata <- Rawdata %>% filter(ID != 3 &  ID != 62 & ID != 63)

#Q1. Attention is helpful for overall working memory performance?
att_wm <- Rawdata %>% group_by(ID) %>% summarise(Corr = mean(Corr)) %>% ungroup()
att_cue_f <- Rawdata %>% filter(TestCond =="Same")
att_cue_f <- att_cue_f %>% group_by(ID, TestCue) %>% summarise(Corr = mean(Corr)) %>% ungroup()
att_cue_f <- att_cue_f %>% spread(key = TestCue, value = Corr)
att_wm <- merge(att_wm, att_cue_f, by = "ID")
att_wm$Att <- att_wm$Cued - att_wm$Uncued
cor(att_wm$Att, att_wm$Corr)
cor(att_wm$Cued, att_wm$Corr)
cor(att_wm$Uncued, att_wm$Corr)
cor(att_wm$Cued,att_wm$Uncued)
ggscatter(att_wm, x = "Att", y = "Corr", color = "black", shape = 21, size = 3,
          add = "reg.line", add.params = list(color ="blue", fill = "lightgray"), # Customize reg. line
          conf.int = TRUE, # Add confidence interval
          cor.coef = TRUE, # Add correlation coefficient. see ?stat_cor
          cor.coeff.args = list(method = "pearson"))
cor.test(att_wm$Cued, att_wm$Uncued)


#Q2
freqcued <- Rawdata %>% filter(TestCond == "NN"  )
mean(freqcued$Resp)

acc_raw_ans <- Rawdata %>% group_by(ID,Ans) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_ans$Answer = factor(acc_raw_ans$Ans, levels=c(1,2), 
                          labels=c("Same","Different"))
acc_raw_ans <- acc_raw_ans %>% select(ID, Answer, Corr)
ggbarplot(acc_raw_ans, x = "Answer", y = "Corr", fill = "Answer", color = "black",
          order = c('Same','Different'), size = 0.5, position = position_dodge(0.8), ylim = c(0.3,0.9),
          bar.width = 0.8, add = "mean_ci") + xlab('Memory task answer') + ylab('Proportion Correct')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False"
  ) + scale_fill_brewer(palette = 'Pastel1')

jasp_acc_ans <- acc_raw_ans %>%  spread(key = Answer, value = Corr)
write.csv(jasp_acc_ans, "ANSWER.csv")


acc_raw_specific <- Rawdata %>% select(ID,Ans, TestCond, TestCue,Block,Corr)
acc_raw_specific <- acc_raw_specific %>% mutate(Condition = ifelse(TestCond == 'Same' & TestCue == 'Cued', 'Cued\nObject',
                                                                   ifelse(TestCond == 'Same' & TestCue == 'Uncued', 'Uncued\nObject',
                                                                   ifelse(TestCond == "CC", 'CC',
                                                                   ifelse(TestCond == "CU", 'CU',
                                                                   ifelse(TestCond == "UU", 'UU',
                                                                   ifelse(TestCond == "CN", 'CN',
                                                                   ifelse(TestCond == "UN", 'UN',
                                                                   ifelse(TestCond == "NN", 'NN', 'what')))))))))
acc_raw_specific_block <- acc_raw_specific %>% select(ID, Condition, Block, Corr) %>% group_by(ID, Condition, Block) %>% 
  summarise(Corr = mean(Corr)) %>% ungroup()
ggline(acc_raw_specific_block, x="Block", y = "Corr", color = "Condition", add = "mean")

acc_raw_specific <- acc_raw_specific %>% select(ID, Condition,Corr) %>% group_by(ID, Condition) %>% 
  summarise(Corr = mean(Corr)) %>% ungroup()

stat.test <- tibble::tribble(
  ~group1, ~group2, ~p.adj, ~p.signif,
  "Cued\nObject", "Uncued\nObject", 0.891, "ns",
  "DT+SS", "DT+DS", 0.024, "*",
  "ST+DS", "DT+DS", 0.232, "ns" )

ggbarplot(acc_raw_specific, x = "Condition", y = "Corr", fill = "Condition", color = "black",
          order = c('Cued\nObject','Uncued\nObject','CC','CU','UU','CN','UN','NN'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci", ylim = c(0.4,1.0)) + xlab('Test Probe Condition') + ylab('Proportion Correct')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 20, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 14, color = "black", family = "sans"),
    axis.text.x = element_text(size = 15),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False"
  ) +
  scale_fill_manual(values = c("#E64B35FF", "#4DBBD5FF" ,"#91D1C2FF","#91D1C2FF","#91D1C2FF",
                               "#F39B7FFF","#F39B7FFF","#7E6148FF"))

jasp_acc_specific <- acc_raw_specific %>%  spread(key = Condition, value = Corr)
write.csv(jasp_acc_specific, "SPECIFIC.csv")

jasp_bindingE <- jasp_acc_specific
jasp_bindingE$Effect <- ((jasp_bindingE$`Same C`+jasp_bindingE$CC)/2) - (jasp_bindingE$`Same U`+jasp_bindingE$UU)/2
cor.test(jasp_bindingE$Effect, jasp_bindingE$CU)
ggplot(data=jasp_bindingE, aes(x=Effect, y=CU))+geom_point()

rt_raw_specific <- Rawdata%>% select(ID, TestCond, TestCue,Block,RT)
rt_raw_specific <- rt_raw_specific %>% mutate(Condition = ifelse(TestCond == 'Same' & TestCue == 'Cued', 'Same C',
                                                                   ifelse(TestCond == 'Same' & TestCue == 'Uncued', 'Same U',
                                                                          ifelse(TestCond == "CC", 'CC',
                                                                                 ifelse(TestCond == "CU", 'CU',
                                                                                        ifelse(TestCond == "UU", 'UU',
                                                                                               ifelse(TestCond == "CN", 'CN',
                                                                                                      ifelse(TestCond == "UN", 'UN',
                                                                                                             ifelse(TestCond == "NN", 'NN', 'what')))))))))
rt_raw_specific_block <- rt_raw_specific %>% select(ID, Condition, RT) %>% group_by(ID, Condition) %>% 
  summarise(RT = mean(RT)) %>% ungroup()
ggbarplot(rt_raw_specific, x = "Condition", y = "RT", fill = "Condition", color = "black",
          order = c('Same C','Same U','CC','CU','UU','CN','UN','NN'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci",) + xlab('Test Probe Condition') + ylab('Reaction Time')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False"
  ) + scale_fill_brewer(palette = 'Pastel1')


# Cued vs. Uncued ---------------------Ans
# Cued vsCorr# Cued vs. Uncued ---------------------Ans
# Cued vs. Uncued ---------------------------------------------------------
#===Cued vs. Uncued (including Same)===
acc_raw_TestCue_same <- Rawdata %>% group_by(ID, TestCue) %>% summarise(Corr = mean(Corr)) %>% ungroup()
ggbarplot(acc_raw_TestCue_same, x = "TestCue", y = "Corr", fill = "TestCue", color = "black",
          order = c('Cued','Combined','Uncued','New'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Test probe') + ylab('Proportion Correct')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False"
  ) + scale_fill_brewer(palette = 'Pastel1')

# Same case
#===Cued vs. Uncued (including Same)===
acc_raw_same_case <- Rawdata %>% filter(Ans == 1) %>% group_by(ID, TestCue) %>% summarise(Corr = mean(Corr)) %>% ungroup()
ggbarplot(acc_raw_same_case, x = "TestCue", y = "Corr", fill = "TestCue", color = "black",
          order = c('Cued','Uncued'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Test probe') + ylab('Proportion Correct')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False"
  ) + scale_fill_brewer(palette = 'Pastel1')


#===Cued vs. Uncued (excluding Same)===
acc_raw_TestCue_diff <- Rawdata %>% filter(Ans == 2) %>% group_by(ID, TestCue) %>% summarise(Corr = mean(Corr)) %>% ungroup()
ggbarplot(acc_raw_TestCue_diff, x = "TestCue", y = "Corr", fill = "TestCue", color = "black",
          order = c('Cued','Combined','Uncued','New'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Test probe') + 
  ylab('Proportion Correct') + scale_fill_brewer(palette = 'Pastel1')

# Test Cond(CC~NN) --------------------------------------------------------
acc_raw_TestCond <- Rawdata %>% filter(Ans == 2) %>%  group_by(ID, TestCond) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_TestCond <- acc_raw_TestCond %>% filter(TestCond != 'Same')
acc_raw_TestCond[,'FA'] = 1 - acc_raw_TestCond$Corr
FigureA<- ggbarplot(acc_raw_TestCond, x = "TestCond", y = "FA", fill = "TestCond", color = "black",
          order = c('CC','CU','UU','CN','UN','NN'), size = 0.5, position = position_dodge(0.8), ylim = c(0,0.4),
          bar.width = 0.8, add = "mean_ci") + xlab('Test probe in the different condition') + 
  ylab('False alarm rate') + scale_fill_npg()
FigureA

# Test Cue(Cued, Combined, Uncued) ----------------------------------------
#===Test Cue===
acc_raw_TestCue <- Rawdata %>% filter(Ans == 2) %>%  group_by(ID, TestCue) %>% summarise(Corr = mean(Corr)) %>% ungroup()
ggbarplot(acc_raw_TestCue, x = "TestCue", y = "Corr", fill = "TestCue", color = "black",
          order = c('Cued','Combined','Uncued','New'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Test probe') + ylab('Proportion Correct')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False"
  ) + scale_fill_brewer(palette = 'Pastel1')

# Cue(Uni vs. Bi) ---------------------------------------------------------
#===Cue Cond
acc_raw_CueCond <- Rawdata %>% group_by(ID, CueCond) %>% summarise(Corr = mean(Corr)) %>% ungroup()
ggbarplot(acc_raw_CueCond, x = "CueCond", y = "Corr", fill = "CueCond", color = "black",
          order = c('Unilateral','Bilateral'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Cue condition') + ylab('Proportion Correct')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False"
  ) + scale_fill_brewer(palette = 'Pastel1')

#===CueCond + TestCond (excluding same); Uni/Bi + CC~NN
acc_raw_CCTC <- Rawdata %>% filter(Ans == 2) %>% group_by(ID, CueCond, TestCond) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_CCTC <- acc_raw_CCTC %>% filter(TestCond != 'Same')
ggbarplot(acc_raw_CCTC, x = "TestCond", y = "Corr", fill = "TestCond", color = "black", facet.by = "CueCond",
          order = c('C+C','C+U','U+U','C+N','U+N','N+N'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci", ylim = c(0.5,1)) + xlab('Cue condition') + ylab('Proportion Correct')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank()
  ) + scale_fill_brewer(palette = 'Pastel1')

#===CueCond + TestCue (excluding same); uni/bi + Cued~Combined
acc_raw_CCTCue <- Rawdata %>% filter(Ans == 2) %>% group_by(ID, CueCond, TestCue) %>% summarise(Corr = mean(Corr)) %>% ungroup()
ggbarplot(acc_raw_CCTCue, x = "TestCue", y = "Corr", fill = "TestCue", color = "black",facet.by = 'CueCond',
          order = c('Cued','Combined','Uncued','New'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Cue condition') + ylab('Proportion Correct')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank()
  ) + scale_fill_brewer(palette = 'Pastel1')

# CueCond+Diagonal --------------------------------------------------------
#===Cue Type; Uni~Diagonal===
acc_raw_CueType <- Rawdata %>% filter(Ans == 2) %>% group_by(ID, CueType) %>% summarise(Corr = mean(Corr)) %>% ungroup()
ggbarplot(acc_raw_CueType, x = "CueType", y = "Corr", fill = "CueType", color = "black",
          order = c('Unilateral','Bilateral','Diagonal'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Cue condition') + ylab('Proportion Correct') +
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False"
  ) + scale_fill_brewer(palette = 'Pastel1')

#===Cue Type + TestCond; Uni~Diagonal + CC~NN === 
acc_raw_CTTC <- Rawdata %>% filter(Ans == 2) %>% group_by(ID, CueType, TestCond) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_CTTC <- acc_raw_CTTC %>% filter(TestCond != 'Same')
ggbarplot(acc_raw_CTTC, x = "TestCond", y = "Corr", fill = "TestCond", color = "black",facet.by = "CueType",
          order = c('CC','CU','UU','CN','UN','NN'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci", ylim = c(0.5,1)) + xlab('Cue condition') + ylab('Proportion Correct')
write.csv(acc_raw_CTTC, 'acc_raw_cttc.csv')

#===Cue Type + TestCue; Bi~Diagonal + Cued~Combined===
acc_raw_CTTCue <- Rawdata %>% filter(Ans == 2) %>% group_by(ID, CueType, TestCue) %>% summarise(Corr = mean(Corr)) %>% ungroup()
ggbarplot(acc_raw_CTTCue, x = "TestCue", y = "Corr", fill = "TestCue", color = "black", legend.title = "CueCond",
         size = 0.5, position = position_dodge(0.8), facet.by = "CueType", order = c('Cued','Combined','Uncued',
                                                                                     'New'),
          bar.width = 0.8, add = "mean_ci") + xlab('Cue condition') + ylab('Proportion Correct')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank()
  ) + scale_fill_brewer(palette = 'Pastel1') + theme_linedraw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())

# JASP -------------------
Jasp_Uni <- Rawdata %>% filter(CueType == 'Unilateral' & Ans == 2) %>% select(ID, TestCond, Corr) %>% 
  group_by(ID, TestCond) %>% summarise(Corr = mean(Corr)) %>% ungroup()
Jasp_Uni <- Jasp_Uni %>% spread(key = TestCond, value = Corr) %>%  rename("Uni_CC" = 'C+C', "Uni_CU" = 'C+U', "Uni_UU" = 'U+U', 
                                                   "Uni_CN" = 'C+N', "Uni_UN" = 'U+N', "Uni_NN" = 'N+N')

Jasp_Bi <- Rawdata %>% filter(CueType == 'Bilateral'& Ans == 2) %>% select(ID, TestCond, Corr) %>% 
  group_by(ID, TestCond) %>% summarise(Corr = mean(Corr)) %>% ungroup()
Jasp_Bi <- Jasp_Bi %>% spread(key = TestCond, value = Corr) %>% rename("Bi_CC" = 'C+C', "Bi_CU" = 'C+U', "Bi_UU" = 'U+U', 
                                                  "Bi_CN" = 'C+N', "Bi_UN" = 'U+N', "Bi_NN" = 'N+N')

Jasp_Dia <- Rawdata %>% filter(CueType == 'Diagonal'& Ans == 2) %>% select(ID, TestCond, Corr) %>% 
  group_by(ID, TestCond) %>% summarise(Corr = mean(Corr)) %>% ungroup() 
Jasp_Dia <- Jasp_Dia%>% spread(key = TestCond, value = Corr) %>% rename("Di_CC" = 'C+C', "Di_CU" = 'C+U', "Di_UU" = 'U+U', 
                                                  "Di_CN" = 'C+N', "Di_UN" = 'U+N', "Di_NN" = 'N+N')
Jasp_CueType <- merge(Jasp_Uni, Jasp_Bi, by = 'ID')
Jasp_CueType <- merge(Jasp_CueType, Jasp_Dia, by = 'ID')
rm(Jasp_Uni,Jasp_Bi, Jasp_Dia)
write.csv(Jasp_CueType, "CueTypeTestCond.csv")


# Number of features ------------------------------------------------------
#===The number of features in WM===
acc_raw_Num <- Rawdata %>% filter(TestCond != 'Same')
acc_raw_Num <- acc_raw_Num %>% group_by(ID, Number) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_Num[,"FA"] = 1 - acc_raw_Num$Corr
FigureB <- ggbarplot(acc_raw_Num, x = "Number", y = "Corr", fill = "Number", color = "black",
          order = c('Two','One','Zero'), size = 0.5, position = position_dodge(0.8), ylim = c(0.25, 1),
          bar.width = 0.8, add = "mean_ci") + xlab('The number of match features') + ylab('Proportion Correct')+
  theme(
    plot.margin = unit(c(1, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False"
  ) + scale_fill_npg()
FigureB

Jasp_num <- acc_raw_Num %>% spread(key = Number, value = Corr)
write.csv(Jasp_num, "Jasp_num.csv")
# RT ----------------------------------------------------------------------
rt_raw_TestCond <- Rawdata %>% filter(Ans == 2) %>% group_by(ID, TestCond) %>% summarise(RT = mean(RT)) %>% ungroup()
ggbarplot(rt_raw_TestCond, x = "TestCond", y = "RT", fill = "TestCond", color = "black",
          order = c('CC','CU','UU','CN','UN','NN'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Test probe') + ylab('Response time (ms)')+ scale_fill_brewer(palette = 'Pastel1')

rt_raw_CueType <- Rawdata %>% group_by(ID, CueType) %>% summarise(RT = mean(RT)) %>% ungroup()
ggbarplot(rt_raw_CueType , x = "CueType", y = "RT", fill = "CueType", color = "black",
          order = c('Unilateral','Bilateral','Diagonal'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Cue condition') + ylab('Response time (ms)')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False"
  ) + scale_fill_brewer(palette = 'Pastel1')

rt_raw_CTTC <- Rawdata %>% filter(Ans == 2) %>% group_by(ID, CueType, TestCond) %>% summarise(RT = mean(RT)) %>% ungroup()
ggbarplot(rt_raw_CTTC , x = "TestCond", y = "RT", fill = "TestCond", color = "black",facet.by = "CueType",
          order = c('C+C','C+U','U+U','C+N','U+N','N+N'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Cue condition') + ylab('Response time (ms)')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "false"
  ) + scale_fill_brewer(palette = 'Pastel1')

rt_raw_RTcuetye <- Rawdata %>% filter(TestCue != 'Combined' & TestCue != 'New' & Number == 'Two' & Corr == 1) %>% 
  select(ID, TestCue, RT) 
rt_raw_RTcuetye <- rt_raw_RTcuetye %>% group_by(ID, TestCue) %>% summarise(RT = mean(RT)) %>% ungroup()
ggbarplot(rt_raw_RTcuetye, x = "TestCue", y = "RT", fill = "TestCue", color = "black",
          order = c('Cued','Combined','Uncued','New'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Test probe') + ylab('Response time (ms)')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False"
  ) + scale_fill_brewer(palette = 'Pastel1')

rt_raw_same <- Rawdata %>% filter(Ans == 1 & Corr == 1) %>% 
  select(ID, TestCue, RT) 
rt_raw_same <- rt_raw_same %>% group_by(ID, TestCue) %>% summarise(RT = mean(RT)) %>% ungroup()
ggbarplot(rt_raw_same, x = "TestCue", y = "RT", fill = "TestCue", color = "black",
          order = c('Cued','Uncued'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Test probe') + ylab('Response time (ms)')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False"
  ) + scale_fill_brewer(palette = 'Pastel1')


#======Sensitivity by Cue condition=========
Sen_Cue <- Rawdata  %>% select(ID, CueType ,Ans, Corr)
Sen_Cue <- Sen_Cue %>% mutate(dprime = ifelse(Ans == 1 & Corr == 1, 'HIT',
                                               ifelse(Ans == 1 & Corr == 0, 'MISS',
                                                      ifelse(Ans == 2 & Corr == 1, 'CR',
                                                             ifelse(Ans == 2 & Corr == 0, 'FA', 'What')))))
Sen_Cue <- Sen_Cue %>% group_by(ID, CueType) %>% count(dprime)
Sen_Cue <- Sen_Cue %>% spread(key = dprime, value = n)
signal <- psycho::dprime(n_hit = Sen_Cue$HIT, n_fa = Sen_Cue$FA, n_miss = Sen_Cue$MISS, n_cr = Sen_Cue$CR,
                         n_targets = Sen_Cue$HIT+Sen_Cue$MISS, n_distractors = Sen_Cue$FA+Sen_Cue$CR, adjusted = TRUE)

Cue_Sens <- data.frame()
Cue_Sens <- cbind(Sen_Cue, signal) %>% convert_as_factor(ID, CueType) %>% ungroup()
rm(signal, Sen_Cue)

ggbarplot(Cue_Sens, x = "CueType", y = "dprime", fill = "CueType", color = "black",
          order = c('Unilateral','Bilateral','Diagonal'), size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Cue condition') + ylab('Sensitivity')+
scale_fill_brewer(palette = 'Pastel1')


#======Sensitivity by Cue condition+Test Condition=========
Sen_CCTC <- Rawdata %>% filter(TestCue != 'Combined' & TestCue != 'New'& Number == 'Two' )  %>% select(ID, CueType, TestCue,Ans, Corr, TestCond) 
Sen_CCTC <- Sen_CCTC %>% mutate(dprime = ifelse(Ans == 1 & Corr == 1, 'HIT',
                                              ifelse(Ans == 1 & Corr == 0, 'MISS',
                                                     ifelse(Ans == 2 & Corr == 1, 'CR',
                                                            ifelse(Ans == 2 & Corr == 0, 'FA', 'What')))))
Sen_CCTC <- Sen_CCTC %>% group_by(ID, TestCue) %>% count(dprime)
Sen_CCTC <- Sen_CCTC %>% spread(key = dprime, value = n)
Sen_CCTC[is.na(Sen_CCTC)] = 0
signal <- psycho::dprime(n_hit = Sen_CCTC$HIT, n_fa = Sen_CCTC$FA, n_miss = Sen_CCTC$MISS, n_cr = Sen_CCTC$CR,
                         n_targets = Sen_CCTC$HIT+Sen_CCTC$MISS, n_distractors = Sen_CCTC$FA+Sen_CCTC$CR, adjusted = TRUE)

CTTC_Sens <- data.frame()
CTTC_Sens <- cbind(Sen_CCTC, signal) %>% convert_as_factor(ID, TestCue) %>% ungroup()
rm(signal, Sen_CCTC)


acc_CTTC <- acc_CTTC %>% mutate(Cued = ifelse(TestCue == "Cued","1",
                                              ifelse(TestCue == "Uncued", "0", "what")))
acc_CTTC$Cued <- as.integer(acc_CTTC$Cued)
CTTC_sens2 <- CTTC_Sens %>% mutate(Cued = ifelse(TestCue == "Cued","1",
                                                 ifelse(TestCue == "Uncued", "0", "what")))
CTTC_sens2$Cued <- as.integer(CTTC_sens2$Cued)

my_roc = roc(CTTC_Sens$TestCue, CTTC_Sens$dprime, levels = c("Cued","Uncued"), direction = ">")
plot.roc(my_roc, col = 'black', print.auc = TRUE, print.auc.col = 'red', print.thres = TRUE,
         print.thres.pch = 19, print.thres.col = 'red', grid = c(0.2,0.2), cex.lab = 1.2)
#2
plot(x = acc_CTTC$Cued, y = acc_CTTC$Corr)
glms <- glm(Corr ~ Cued, data= acc_CTTC, family = binomial)
summary(glms)
coef(glms) #beta coefficients
coefci(glms) #95% CI
coeftest(glms) #pvalue


lines(acc_CTTC$Cued, glm.fit$fitted.values)
roc(acc_CTTC$Corr, glm.fit$fitted.values, plot = TRUE)
par(pty = "s")

#3
data(acc_CTTC, package = "moonBook")


FigureC <- ggviolin(CTTC_Sens, x = "TestCue", y = "dprime", fill = "TestCue", color = "black",
          order = c('Cued','Uncued'), size = 0.5, position = position_dodge(0.8),
          bar.width = 0.8, add = "boxplot", add.params = list(fill = "white")) + xlab('Test probe') + ylab("Sensitivity (d')")+
  
  theme(
    plot.margin = unit(c(1, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "false"
  ) + scale_fill_npg()
FigureC

ggbarplot(CTTC_Sens, x = "TestCue", y = "dprime", fill = "TestCue", color = "black", facet.by = "CueType",
         order = c('Cued','Uncued'), size = 1, position = position_dodge(0.8), 
         bar.width = 0.8, add = "mean_ci", add.params = list(fill = "white")) + xlab('Cue condition') + ylab('Sensitivity')+
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "false"
  ) + scale_fill_brewer(palette = 'Paired')

#
Jasp_sens <- CTTC_Sens %>% select(ID, TestCue, dprime) %>% group_by(ID, TestCue) %>%
  summarise(dprime = mean(dprime)) %>% ungroup()
Jasp_sens <- Jasp_sens %>% spread(key = TestCue, value= dprime)
write.csv(Jasp_sens, "Jasp_sens.csv")

# JASP --------------------------------------------------------------------
#Cue vs. Uncued
Jasp_CueUncue <- acc_raw_TestCue_diff %>% spread(key = TestCue, value = Corr)
Jasp_TestCond <- acc_raw_TestCond %>% spread(key = TestCond, value = FA)
Jasp_TestCue <- acc_raw_TestCue %>% spread(key = TestCue, value = Corr)
Jasp_CueUniBi <- acc_raw_CueCond %>% spread(key = CueCond, value = Corr)
Jasp_Cuetype <- acc_raw_CueType %>% spread(key = CueType, value = Corr) %>% rename(Uni = 'Unilateral', Bi = 'Bilateral',
                                                                           Dia = 'Diagonal')
write.csv(Jasp_CueUncue, "CueUncue.csv")
write.csv(Jasp_TestCond, "TestCond.csv")
write.csv(Jasp_TestCue, "TestCue.csv")
write.csv(Jasp_CueUniBi, "CueUniBi.csv")
write.csv(Jasp_Cuetype, "Cuetype.csv")


Jasp_CCTC_Uni <- acc_raw_CCTC %>% filter(CueCond == 'Unilateral') %>% select(ID, TestCond, Corr) %>%
  spread(key = TestCond, value = Corr) %>%  rename("Uni_CC" = 'C+C', "Uni_CU" = 'C+U', "Uni_UU" = 'U+U', 
                                                  "Uni_CN" = 'C+N', "Uni_UN" = 'U+N', "Uni_NN" = 'N+N')
Jasp_CCTC_Bi <- acc_raw_CCTC %>% filter(CueCond == 'Bilateral') %>% select(ID, TestCond, Corr) %>%
  spread(key = TestCond, value = Corr) %>% rename("Bi_CC" = 'C+C', "Bi_CU" = 'C+U', "Bi_UU" = 'U+U', 
                                                 "Bi_CN" = 'C+N', "Bi_UN" = 'U+N', "Bi_NN" = 'N+N')
Jasp_CCTC <- merge(Jasp_CCTC_Uni,Jasp_CCTC_Bi, by = 'ID')
rm(Jasp_CCTC_Uni,Jasp_CCTC_Bi)
write.csv(Jasp_CCTC, "CueCondTestCond.csv")


Jasp_CCTcue_Uni <- acc_raw_CCTCue %>% filter(CueCond == 'Unilateral') %>% select(ID, TestCue, Corr) %>%
  spread(key = TestCue, value = Corr) %>%  rename("Uni_Cued" = Cued, "Uni_Combined" = Combined, "Uni_Uncued" = Uncued, 
                                                   "Uni_New" = New)
Jasp_CCTcue_Bi <- acc_raw_CCTCue %>% filter(CueCond == 'Bilateral') %>% select(ID, TestCue, Corr) %>%
  spread(key = TestCue, value = Corr) %>%  rename("Bi_Cued" = Cued, "Bi_Combined" = Combined, "Bi_Uncued" = Uncued, 
                                                  "Bi_New" = New)
Jasp_CCTCue <- merge(Jasp_CCTcue_Uni,Jasp_CCTcue_Bi, by = 'ID')
rm(Jasp_CCTcue_Uni,Jasp_CCTcue_Bi)
write.csv(Jasp_CCTCue, "CueCondTestCue.csv")





Jasp_CTTCue_uni <- acc_raw_CTTCue %>% filter(CueType == 'Unilateral') %>% select(ID, TestCue, Corr) %>%
  spread(key = TestCue, value = Corr) %>%  rename("Uni_Cued" = Cued, "Uni_Combined" = Combined, "Uni_Uncued" = Uncued, 
                                                  "Uni_New" = New)
Jasp_CTTCue_Bi <- acc_raw_CTTCue %>% filter(CueType == 'Bilateral') %>% select(ID, TestCue, Corr) %>%
  spread(key = TestCue, value = Corr) %>%  rename("Bi_Cued" = Cued, "Bi_Combined" = Combined, "Bi_Uncued" = Uncued, 
                                                  "Bi_New" = New)
Jasp_CTTCue_dia <- acc_raw_CTTCue %>% filter(CueType == 'Diagonal') %>% select(ID, TestCue, Corr) %>%
  spread(key = TestCue, value = Corr) %>%  rename("Di_Cued" = Cued, "Di_Combined" = Combined, "Di_Uncued" = Uncued, 
                                                  "Di_New" = New)
Jasp_CTTCue <- merge(Jasp_CTTCue_uni, Jasp_CTTCue_Bi, by = 'ID')
Jasp_CTTCue <- merge(Jasp_CTTCue, Jasp_CTTCue_dia, by = 'ID')
rm(Jasp_CTTCue_uni,Jasp_CTTCue_dia, Jasp_CTTCue_Bi)
write.csv(Jasp_CTTCue, "CueTypeTestCue.csv")

Jasp_num <- acc_raw_Num %>% spread(key = Number, value = Corr)
write.csv(Jasp_num, "Number.csv")


#Graph
result_graph1 <- ggarrange(FigureC, FigureA, labels = c("A","B"),ncol = 2, nrow = 1)
result_graph1
ggsave("result_graph1.png", width = 12, height = 5, dpi = 300)

result_graph2 <- ggarrange(FigureB, FigureC, labels = c("A","B", ncol = 2, nrow =1))
result_graph2
ggsave("result_graph2.png", width = 12, height = 5, dpi = 300)

result_graph3 <- ggarrange(FigureA, FigureB, FigureC, labels = c("A","B","C"), ncol = 2, nrow = 2)
result_graph3
ggsave("result_graph3.png", width = 5, height = 12, dpi = 300)



#Sensitivity 
#zero feature match
Sen_zero <- Rawdata %>% filter(TestCond == 'Same' | Number == 'Zero' )  %>% select(ID, TestCond, Number,TestCue,Ans, Corr) 
Sen_zero <- Sen_zero %>% mutate(dprime = ifelse(Ans == 1 & Corr == 1, 'HIT',
                                                ifelse(Ans == 1 & Corr == 0, 'MISS',
                                                       ifelse(Ans == 2 & Corr == 1, 'CR',
                                                              ifelse(Ans == 2 & Corr == 0, 'FA', 'What')))))
Sen_zero_cue <- Sen_zero %>% filter(TestCue != 'Uncued') %>% group_by(ID) %>% count(dprime) %>% ungroup()
Sen_zero_cue <-Sen_zero_cue %>% spread(key = dprime, value = n)
Sen_zero_cue[is.na(Sen_zero_cue)] = 0
signal <- psycho::dprime(n_hit = Sen_zero_cue$HIT, n_fa = Sen_zero_cue$FA, n_miss = Sen_zero_cue$MISS, n_cr = Sen_zero_cue$CR,
                         n_targets = Sen_zero_cue$HIT+Sen_zero_cue$MISS, n_distractors = Sen_zero_cue$FA+Sen_zero_cue$CR, adjusted = TRUE)
Zero_sens <- data.frame()
Zero_sens <- cbind(Sen_zero_cue, signal) 
Zero_dprime <- Zero_sens %>% select(ID, dprime) %>% rename('Cued_Zero' = dprime)

Sen_zero_uncue <- Sen_zero %>% filter(TestCue != 'Cued') %>% group_by(ID) %>% count(dprime) %>% ungroup()
Sen_zero_uncue <-Sen_zero_uncue %>% spread(key = dprime, value = n)
Sen_zero_uncue[is.na(Sen_zero_uncue)] = 0
signal <- psycho::dprime(n_hit = Sen_zero_uncue$HIT, n_fa = Sen_zero_uncue$FA, n_miss = Sen_zero_uncue$MISS, n_cr = Sen_zero_uncue$CR,
                         n_targets = Sen_zero_uncue$HIT+Sen_zero_uncue$MISS, n_distractors = Sen_zero_uncue$FA+Sen_zero_uncue$CR, adjusted = TRUE)
Zero_sens <- data.frame()
Zero_sens <- cbind(Sen_zero_uncue, signal) 
Zero_uncue <- Zero_sens %>% select(ID, dprime) %>% rename('Uncued_Zero' = dprime)

Zero_dprime <- merge(Zero_dprime, Zero_uncue, by = "ID")

#zero feature match
Sen_zero <- Rawdata %>% filter(TestCond == 'Same' | Number == 'Zero' )  %>% select(ID, TestCond, Number,TestCue,Ans, Corr) 
Sen_zero <- Sen_zero %>% mutate(dprime = ifelse(Ans == 1 & Corr == 1, 'HIT',
                                                ifelse(Ans == 1 & Corr == 0, 'MISS',
                                                       ifelse(Ans == 2 & Corr == 1, 'CR',
                                                              ifelse(Ans == 2 & Corr == 0, 'FA', 'What')))))
Sen_zero_cue <- Sen_zero %>% filter(TestCue != 'Uncued') %>% group_by(ID) %>% count(dprime) %>% ungroup()
Sen_zero_cue <-Sen_zero_cue %>% spread(key = dprime, value = n)
Sen_zero_cue[is.na(Sen_zero_cue)] = 0
signal <- psycho::dprime(n_hit = Sen_zero_cue$HIT, n_fa = Sen_zero_cue$FA, n_miss = Sen_zero_cue$MISS, n_cr = Sen_zero_cue$CR,
                         n_targets = Sen_zero_cue$HIT+Sen_zero_cue$MISS, n_distractors = Sen_zero_cue$FA+Sen_zero_cue$CR, adjusted = TRUE)
Zero_sens <- data.frame()
Zero_sens <- cbind(Sen_zero_cue, signal) 
Zero_dprime <- Zero_sens %>% select(ID, dprime) %>% rename('Cued_Zero' = dprime)

Sen_zero_uncue <- Sen_zero %>% filter(TestCue != 'Cued') %>% group_by(ID) %>% count(dprime) %>% ungroup()
Sen_zero_uncue <-Sen_zero_uncue %>% spread(key = dprime, value = n)
Sen_zero_uncue[is.na(Sen_zero_uncue)] = 0
signal <- psycho::dprime(n_hit = Sen_zero_uncue$HIT, n_fa = Sen_zero_uncue$FA, n_miss = Sen_zero_uncue$MISS, n_cr = Sen_zero_uncue$CR,
                         n_targets = Sen_zero_uncue$HIT+Sen_zero_uncue$MISS, n_distractors = Sen_zero_uncue$FA+Sen_zero_uncue$CR, adjusted = TRUE)
Zero_sens <- data.frame()
Zero_sens <- cbind(Sen_zero_uncue, signal) 
Zero_uncue <- Zero_sens %>% select(ID, dprime) %>% rename('Uncued_Zero' = dprime)
Zero_dprime <- merge(Zero_dprime, Zero_uncue, by = "ID")

#one feature match
#cued
Sen_one <- Rawdata %>% filter(TestCond == 'Same' | Number == 'One' )  %>% select(ID, TestCond, Number,TestCue,Ans, Corr) 
Sen_one <- Sen_one %>% mutate(dprime = ifelse(Ans == 1 & Corr == 1, 'HIT',
                                              ifelse(Ans == 1 & Corr == 0, 'MISS',
                                                     ifelse(Ans == 2 & Corr == 1, 'CR',
                                                            ifelse(Ans == 2 & Corr == 0, 'FA', 'What')))))
Sen_one <- Sen_one %>% group_by(ID, TestCue) %>% count(dprime)
Sen_one <- Sen_one %>% spread(key = dprime, value = n)
Sen_one[is.na(Sen_one)] = 0
signal <- psycho::dprime(n_hit = Sen_one$HIT, n_fa = Sen_one$FA, n_miss = Sen_one$MISS, n_cr = Sen_one$CR,
                         n_targets = Sen_one$HIT+Sen_one$MISS, n_distractors = Sen_one$FA+Sen_one$CR, adjusted = TRUE)

One_dprime <- data.frame()
One_dprime <- cbind(Sen_one, signal)
rm(signal, Sen_one)

One_cue <- One_dprime %>% filter(TestCue == "Cued") 
One_cue <- One_cue %>% select(ID, dprime) %>% rename("Cued_One" = dprime)
One_uncue <- One_dprime %>% filter(TestCue != "Cued") 
One_uncue <- One_uncue %>% select(ID, dprime) %>% rename("Uncued_One" = dprime)
Zero_dprime <- merge(Zero_dprime, One_uncue, by = "ID")
Zero_dprime <- merge(Zero_dprime, One_cue, by = "ID")
Zero_dprime <- Zero_dprime %>% select(ID, Cued_Zero, Uncued_Zero, Cued_One, Uncued_One)

#two feature match
#cued
Sen_two <- Rawdata %>% filter(TestCond == 'Same' | Number == 'Two' )
Sen_two <- Sen_two %>% filter(TestCue != "Combined")
Sen_two <- Sen_two %>% mutate(dprime = ifelse(Ans == 1 & Corr == 1, 'HIT',
                                              ifelse(Ans == 1 & Corr == 0, 'MISS',
                                                     ifelse(Ans == 2 & Corr == 1, 'CR',
                                                            ifelse(Ans == 2 & Corr == 0, 'FA', 'What')))))
Sen_two <- Sen_two %>% group_by(ID, TestCue) %>% count(dprime)
Sen_two <- Sen_two %>% spread(key = dprime, value = n)
Sen_two[is.na(Sen_two)] = 0
signal <- psycho::dprime(n_hit = Sen_two$HIT, n_fa = Sen_two$FA, n_miss = Sen_two$MISS, n_cr = Sen_two$CR,
                         n_targets = Sen_two$HIT+Sen_two$MISS, n_distractors = Sen_two$FA+Sen_two$CR, adjusted = TRUE)

two_dprime <- data.frame()
two_dprime <- cbind(Sen_two, signal)
rm(signal, Sen_two)

two_cue <- two_dprime %>% filter(TestCue == "Cued") 
two_cue <- two_cue %>% select(ID, dprime) %>% rename("Cued_Two" = dprime)
two_uncue <- two_dprime %>% filter(TestCue != "Cued") 
two_uncue <- two_uncue %>% select(ID, dprime) %>% rename("Uncued_Two" = dprime)

two_cue <- two_cue %>% select(ID, Cued_two)

Zero_dprime <- merge(Zero_dprime, two_cue, by = "ID")
Zero_dprime <- merge(Zero_dprime, two_uncue, by = "ID")

Zero_dprime <- Zero_dprime %>% select(ID, Cued_Zero, Uncued_Zero, Cued_One, Uncued_One, Cued_Two, Uncued_Two)
write.csv(Zero_dprime, "DPRIME.csv")

DPRIME <- Zero_dprime %>% gather('Cued_Zero', 'Uncued_Zero', 'Cued_One', 'Uncued_One', 'Cued_Two', 'Uncued_Two',
                                 key = 'Cond1', value = 'dprime')
DPRIME <- DPRIME %>% separate(Cond1, into = c("TestCue","Number"), sep = "_")

ggviolin(DPRIME, x = "Number", y = "dprime", fill = "TestCue", color = "black",
         add = "mean_ci", size = 0.5, position = position_dodge(0.8),
         bar.width = 0.8, ylim = c(-2, 7), legend.title = "") + 
  xlab('The number of matching features') + ylab("Sensitivity (d')")+
  theme(
    plot.margin = unit(c(1, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 20, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 14, color = "black", family = "sans"),
    axis.text.x = element_text(size = 15),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank()
  ) + scale_fill_npg()
write.csv(DPRIME, "DPRIME2.csv")
