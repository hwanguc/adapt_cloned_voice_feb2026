# Author: Han Wang

### Date: 9 Feb 2026
### This script contains GLMM models for analysing the speech intelligibility data.
### Experiment is replaced by Experiment 2 so only Exp2 is relevant.

# Load packages and define some functions

library(car)
library(dplyr)
library(tidyr)

library(ggplot2)
library(ggsci)
library(ggeffects)
#library(sjPlot)
library(forcats)

library(lme4)
library(lmerTest)

library(quickpsy)


library(mgcv)
library(mgcViz)
library(itsadug)

library(afex)
library(emmeans)

# Data prep:

## Raw data intelligibility

dat_raw<-read.csv("intelligibility_final.csv")

dat_raw$Trial<-as.numeric(dat_raw$Trial)
dat_raw$Type<-as.character(dat_raw$Type)
dat_raw$Order<-as.character(dat_raw$Order)

dat_raw$Participant.Public.ID<-as.character(dat_raw$Participant.Public.ID)
dat_raw$Sentence<-as.character(dat_raw$Sentence)

dat_raw$Total<-5

library(Rmisc)
dat_se <- summarySE(dat_raw, measurevar="Accuracy", groupvars=c("Trial","Type","Order")) # aggregate the raw data for plotting
dat_se_notrial <-summarySE(dat_raw, measurevar="Accuracy", groupvars=c("Type","Order"))
detach("package:Rmisc", unload=TRUE)

# GLMER - BF10 extraction:

m_exp3_bf <- glmer(cbind(IndividualWordsCorrect,Total-IndividualWordsCorrect)~1+log(Trial)*Type*Order+(1|Participant),
                     data=dat_raw, family = binomial(link = "logit"), 
                     control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=60e5)))
summary(m_exp3_bf)

m_exp3_bf_noint <- glmer(cbind(IndividualWordsCorrect,Total-IndividualWordsCorrect)~1+log(Trial)+Type+Order+log(Trial):Type+Order:Type+log(Trial):Order+(1|Participant),
                   data=dat_raw, family = binomial(link = "logit"), 
                   control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=60e5)))
summary(m_exp3_bf_noint)


BF01_m_exp3_bf<-exp((BIC(m_exp3_bf) - BIC(m_exp3_bf_noint))/2) # Get BF01 by contrasting the BIC of the two models
BF10_m_exp3_bf<-1/BF01_m_exp3_bf # Get BF10


# GLMER - intelligiblity:

## model full:

m_exp3_full <- glmer(cbind(IndividualWordsCorrect,Total-IndividualWordsCorrect)~1+log(Trial)*Type*Order+(1+log(Trial)*Type|Participant)+(1+Type*Order|Sentence),
                     data=dat_raw, family = binomial(link = "logit"), 
                     control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=60e5)))
summary(m_exp3_full)


### plot:

#### extract predictions:

gg_m_exp3_full<-ggpredict(m_exp3_full, term = c("Trial[all]","Type","Order"))
plot(gg_m_exp3_full)

gg_m_exp3_full<-data.frame(gg_m_exp3_full)
gg_m_exp3_full$Trial<-gg_m_exp3_full$x
gg_m_exp3_full$Type<-gg_m_exp3_full$group
gg_m_exp3_full$Order<-gg_m_exp3_full$facet


#### gg plot

m_exp3_full_reorder<-c('1','2') # reorder the levels for plotting

facet_labels<-c("1" = "Order 1: Human -> Clone", "2" = "Order 2: Clone -> Human") # Set the label for panels in the plot

dat_se_reorder <- dat_se %>% 
  mutate(Order = fct_relevel(Order, m_exp3_full_reorder)) # reorder the raw data per level of task

m_exp3_full_prediction_reorder<-gg_m_exp3_full %>% 
  mutate(Order = fct_relevel(Order, m_exp3_full_reorder)) # reorder the prediction per level of task

plot_m_exp3_full<-ggplot(dat_se_reorder,aes(x=Trial, y=Accuracy,color=Type, shape=Type)) + 
  geom_errorbar(aes(ymin=Accuracy-se, ymax=Accuracy+se), width=.1) +
  geom_point() +
  geom_line(data=m_exp3_full_prediction_reorder, aes(x=x, y=predicted*100,color=Type), size=.6) +
  geom_ribbon(data=m_exp3_full_prediction_reorder, aes(ymin=conf.low*100, ymax=conf.high*100, x=Trial, y=predicted*100,fill=Type,color=Type), alpha = 0.2) +# error band
  scale_y_continuous(breaks = seq(30, 100, by = 10),limits=c(30, 100))+
  scale_fill_manual(name = "Type", values = c("#E69F00", "#56B4E9")) +
  labs(x="Trial number", y = "%Correct")+
  theme_minimal()+
  facet_wrap(~Order,
             labeller = labeller(Order = facet_labels)) # main figure


plot_m_exp3_full+
  theme(plot.title = element_text(size = 13,hjust=0.5), 
        axis.text.x = element_text(size=11.5,angle = 0, hjust = 0.5),
        axis.title.x = element_text(size=12),
        axis.title.y = element_text(size=12),
        strip.text.x = element_text(size = 11),
        legend.title = element_text(size=12),
        legend.text = element_text(size=11)) # update the formatting for the plot


## model 1:

m_exp3_1 <- glmer(cbind(IndividualWordsCorrect,Total-IndividualWordsCorrect)~1+log(Trial)*Type*Order+(1+log(Trial)+Type|Participant)+(1+Order|Sentence),
                     data=dat_raw, family = binomial(link = "logit"), 
                     control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=60e5)))
summary(m_exp3_1)

### plot:

#### extract predictions:

gg_m_exp3_1<-ggpredict(m_exp3_1, term = c("Trial[all]","Type","Order"))
plot(gg_m_exp3_1)

gg_m_exp3_1<-data.frame(gg_m_exp3_1)
gg_m_exp3_1$Trial<-gg_m_exp3_1$x
gg_m_exp3_1$Type<-gg_m_exp3_1$group
gg_m_exp3_1$Order<-gg_m_exp3_1$facet


#### gg plot

m_exp3_1_reorder<-c('1','2') # reorder the levels for plotting

facet_labels<-c("1" = "Order 1: Human -> Clone", "2" = "Order 2: Clone -> Human") # Set the label for panels in the plot

dat_se_reorder <- dat_se %>% 
  mutate(Order = fct_relevel(Order, m_exp3_1_reorder)) # reorder the raw data per level of task

m_exp3_1_prediction_reorder<-gg_m_exp3_1 %>% 
  mutate(Order = fct_relevel(Order, m_exp3_1_reorder)) # reorder the prediction per level of task

plot_m_exp3_1<-ggplot(dat_se_reorder,aes(x=Trial, y=Accuracy,color=Type, shape=Type)) + 
  geom_errorbar(aes(ymin=Accuracy-se, ymax=Accuracy+se), width=.1) +
  geom_point() +
  geom_line(data=m_exp3_1_prediction_reorder, aes(x=x, y=predicted*100,color=Type), size=.6) +
  geom_ribbon(data=m_exp3_1_prediction_reorder, aes(ymin=conf.low*100, ymax=conf.high*100, x=Trial, y=predicted*100,fill=Type,color=Type), alpha = 0.2) +# error band
  scale_y_continuous(breaks = seq(30, 100, by = 10),limits=c(30, 100))+
  scale_fill_manual(name = "Type", values = c("#E69F00", "#56B4E9")) +
  labs(x="Trial number", y = "%Correct")+
  theme_minimal()+
  facet_wrap(~Order,
             labeller = labeller(Order = facet_labels)) # main figure


plot_m_exp3_1+
  theme(plot.title = element_text(size = 13,hjust=0.5), 
        axis.text.x = element_text(size=11.5,angle = 0, hjust = 0.5),
        axis.title.x = element_text(size=12),
        axis.title.y = element_text(size=12),
        strip.text.x = element_text(size = 11),
        legend.title = element_text(size=12),
        legend.text = element_text(size=11)) # update the formatting for the plot


## model 2:

m_exp3_2 <- glmer(cbind(IndividualWordsCorrect,Total-IndividualWordsCorrect)~1+log(Trial)*Type*Order+(1+log(Trial)+Type|Participant)+(1+Type|Sentence),
                  data=dat_raw, family = binomial(link = "logit"), 
                  control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=60e5)))
summary(m_exp3_2)

### plot:

#### extract predictions:

gg_m_exp3_2<-ggpredict(m_exp3_2, term = c("Trial[all]","Type","Order"))
plot(gg_m_exp3_2)

gg_m_exp3_2<-data.frame(gg_m_exp3_2)
gg_m_exp3_2$Trial<-gg_m_exp3_2$x
gg_m_exp3_2$Type<-gg_m_exp3_2$group
gg_m_exp3_2$Order<-gg_m_exp3_2$facet


#### gg plot

m_exp3_2_reorder<-c('1','2') # reorder the levels for plotting

facet_labels<-c("1" = "Order 1: Human -> Clone", "2" = "Order 2: Clone -> Human") # Set the label for panels in the plot

dat_se_reorder <- dat_se %>% 
  mutate(Order = fct_relevel(Order, m_exp3_2_reorder)) # reorder the raw data per level of task

m_exp3_2_prediction_reorder<-gg_m_exp3_2 %>% 
  mutate(Order = fct_relevel(Order, m_exp3_2_reorder)) # reorder the prediction per level of task

plot_m_exp3_2<-ggplot(dat_se_reorder,aes(x=Trial, y=Accuracy,color=Type, shape=Type)) + 
  geom_errorbar(aes(ymin=Accuracy-se, ymax=Accuracy+se), width=.1) +
  geom_point() +
  geom_line(data=m_exp3_2_prediction_reorder, aes(x=x, y=predicted*100,color=Type), size=.6) +
  geom_ribbon(data=m_exp3_2_prediction_reorder, aes(ymin=conf.low*100, ymax=conf.high*100, x=Trial, y=predicted*100,fill=Type,color=Type), alpha = 0.2) +# error band
  scale_y_continuous(breaks = seq(30, 100, by = 10),limits=c(30, 100))+
  scale_fill_manual(name = "Type", values = c("#E69F00", "#56B4E9")) +
  labs(x="Trial number", y = "%Correct")+
  theme_minimal()+
  facet_wrap(~Order,
             labeller = labeller(Order = facet_labels)) # main figure


plot_m_exp3_2+
  theme(plot.title = element_text(size = 13,hjust=0.5), 
        axis.text.x = element_text(size=11.5,angle = 0, hjust = 0.5),
        axis.title.x = element_text(size=12),
        axis.title.y = element_text(size=12),
        strip.text.x = element_text(size = 11),
        legend.title = element_text(size=12),
        legend.text = element_text(size=11)) # update the formatting for the plot


## model 3:

m_exp3_3 <- glmer(cbind(IndividualWordsCorrect,Total-IndividualWordsCorrect)~1+log(Trial)*Type*Order+(1+log(Trial)+Type|Participant)+(1|Sentence),
                  data=dat_raw, family = binomial(link = "logit"), 
                  control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=60e5)))
summary(m_exp3_3)

anova(m_exp3_1,m_exp3_3)

### plot:

#### extract predictions:

gg_m_exp3_3<-ggpredict(m_exp3_3, term = c("Trial[all]","Type","Order"))
plot(gg_m_exp3_3)

gg_m_exp3_3<-data.frame(gg_m_exp3_3)
gg_m_exp3_3$Trial<-gg_m_exp3_3$x
gg_m_exp3_3$Type<-gg_m_exp3_3$group
gg_m_exp3_3$Order<-gg_m_exp3_3$facet


#### gg plot

m_exp3_3_reorder<-c('1','2') # reorder the levels for plotting

facet_labels<-c("1" = "Order 1: Human -> Clone", "2" = "Order 2: Clone -> Human") # Set the label for panels in the plot

dat_se_reorder <- dat_se %>% 
  mutate(Order = fct_relevel(Order, m_exp3_3_reorder)) # reorder the raw data per level of task

m_exp3_3_prediction_reorder<-gg_m_exp3_3 %>% 
  mutate(Order = fct_relevel(Order, m_exp3_3_reorder)) # reorder the prediction per level of task

plot_m_exp3_3<-ggplot(dat_se_reorder,aes(x=Trial, y=Accuracy,color=Type, shape=Type)) + 
  geom_errorbar(aes(ymin=Accuracy-se, ymax=Accuracy+se), width=.1) +
  geom_point() +
  geom_line(data=m_exp3_3_prediction_reorder, aes(x=x, y=predicted*100,color=Type), size=.6) +
  geom_ribbon(data=m_exp3_3_prediction_reorder, aes(ymin=conf.low*100, ymax=conf.high*100, x=Trial, y=predicted*100,fill=Type,color=Type), alpha = 0.2) +# error band
  scale_y_continuous(breaks = seq(30, 100, by = 10),limits=c(30, 100))+
  scale_fill_manual(name = "Type", values = c("#E69F00", "#56B4E9")) +
  labs(x="Trial number", y = "%Correct")+
  theme_minimal()+
  facet_wrap(~Order,
             labeller = labeller(Order = facet_labels)) # main figure


plot_m_exp3_3+
  theme(plot.title = element_text(size = 13,hjust=0.5), 
        axis.text.x = element_text(size=11.5,angle = 0, hjust = 0.5),
        axis.title.x = element_text(size=12),
        axis.title.y = element_text(size=12),
        strip.text.x = element_text(size = 11),
        legend.title = element_text(size=12),
        legend.text = element_text(size=11)) # update the formatting for the plot


## model 4: best model

m_exp3_4 <- glmer(cbind(IndividualWordsCorrect,Total-IndividualWordsCorrect)~1+log(Trial)*Type*Order+(1+log(Trial)+Type|Participant),
                  data=dat_raw, family = binomial(link = "logit"), 
                  control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=60e5)))
summary(m_exp3_4)

anova(m_exp3_1,m_exp3_4)



m_exp3_4_human <- glmer(cbind(IndividualWordsCorrect,Total-IndividualWordsCorrect)~1+log(Trial)*relevel(as.factor(Type), ref="human")*Order+(1+log(Trial)+Type|Participant),
                  data=dat_raw, family = binomial(link = "logit"), 
                  control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=60e5)))
summary(m_exp3_4_human)

m_exp3_4_order2 <- glmer(cbind(IndividualWordsCorrect,Total-IndividualWordsCorrect)~1+log(Trial)*Type*relevel(as.factor(Order), ref="2")+(1+log(Trial)+Type|Participant),
                  data=dat_raw, family = binomial(link = "logit"), 
                  control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=60e5)))
summary(m_exp3_4_order2)


### plot:

#### extract predictions:

gg_m_exp3_4<-ggpredict(m_exp3_4, term = c("Trial[all]","Type","Order"))
plot(gg_m_exp3_4)

gg_m_exp3_4<-data.frame(gg_m_exp3_4)
gg_m_exp3_4$Trial<-gg_m_exp3_4$x
gg_m_exp3_4$Type<-gg_m_exp3_4$group
gg_m_exp3_4$Order<-gg_m_exp3_4$facet


#### gg plot

m_exp3_4_reorder<-c('1','2') # reorder the levels for plotting

facet_labels<-c("1" = "Order 1: Human -> Clone", "2" = "Order 2: Clone -> Human") # Set the label for panels in the plot

dat_se_reorder <- dat_se %>% 
  mutate(Order = fct_relevel(Order, m_exp3_4_reorder)) # reorder the raw data per level of task

m_exp3_4_prediction_reorder<-gg_m_exp3_4 %>% 
  mutate(Order = fct_relevel(Order, m_exp3_4_reorder)) # reorder the prediction per level of task

plot_m_exp3_4<-ggplot(dat_se_reorder,aes(x=Trial, y=Accuracy,color=Type, shape=Type)) + 
  geom_errorbar(aes(ymin=Accuracy-se, ymax=Accuracy+se), width=.1) +
  geom_point() +
  geom_line(data=m_exp3_4_prediction_reorder, aes(x=x, y=predicted*100,color=Type), size=.6) +
  geom_ribbon(data=m_exp3_4_prediction_reorder, aes(ymin=conf.low*100, ymax=conf.high*100, x=Trial, y=predicted*100,fill=Type,color=Type), alpha = 0.2) +# error band
  scale_y_continuous(breaks = seq(30, 100, by = 10),limits=c(30, 100))+
  scale_fill_manual(name = "Type", values = c("#E69F00", "#56B4E9")) +
  labs(x="Trial number", y = "%Correct")+
  theme_minimal()+
  facet_wrap(~Order,
             labeller = labeller(Order = facet_labels)) # main figure


plot_m_exp3_4+
  theme(plot.title = element_text(size = 13,hjust=0.5), 
        axis.text.x = element_text(size=11.5,angle = 0, hjust = 0.5),
        axis.title.x = element_text(size=12),
        axis.title.y = element_text(size=12),
        strip.text.x = element_text(size = 11),
        legend.title = element_text(size=12),
        legend.text = element_text(size=11)) # update the formatting for the plot

### post-hoc analysis:

m_exp3_4_afex <- (mixed(cbind(IndividualWordsCorrect,Total-IndividualWordsCorrect)~1+log(Trial)*Type*Order+(1+log(Trial)+Type|Participant),
                  data=dat_raw, method = "LRT",family = binomial(link = "logit"), 
                  control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=60e5))))

summary(m_exp3_4_afex)
nice(m_exp3_4_afex)
anova(m_exp3_4_afex)

(emm_m_exp3_4_afex_type<-emmeans(m_exp3_4_afex,"Type")) # estimation for task-wise performance using library(afex)
pairs(emm_m_exp3_4_afex_type,adjust="holm") # pair-wise comparison results for task conditions

(emm_m_exp2_1_afex_typeXorder<-emmeans(m_exp3_4_afex, specs = ~ Type:Order, type = "response"))
(contrast(emm_m_exp2_1_afex_typeXorder, method = "pairwise", adjust = "holm"))

(emm_m_exp2_1_afex<-emmeans(m_exp3_4_afex, specs = ~ Type:Order:log(Trial), type = "response"))
(contrast(emm_m_exp2_1_afex, method = "pairwise", adjust = "holm"))

#### em trends:

##### Get the slopes for log(Trial) for each combination of Type and Order
slopes_3way <- emtrends(m_exp3_4_afex, ~ Type * Order, var = "log(Trial)")

##### Compare the slopes to see where the learning rates differ
pairs(slopes_3way)


##### Calculate means for Type within each level of Order
emm_2way <- emmeans(m_exp3_4_afex, ~ Type | Order)

##### Pairwise comparisons
pairs(emm_2way)


pairs(emm_2way, by = NULL, interaction = "pairwise")


##### Calculate means for Type within each level of Order
emm_2way_orderbytype <- emmeans(m_exp3_4_afex, ~ Order | Type)

##### Pairwise comparisons
pairs(emm_2way_orderbytype)


# 2AFC responses:

## Data:

dat_exp3_abx <- read.csv("2AFC_final.csv")

dat_exp3_abx <- dat_exp3_abx %>%
  mutate(VoiceType = case_when(
    Response == "First" & Correct == 1 ~ audio1,
    Response == "First" & Correct == 0 ~ audio2,
    Response == "Second" & Correct == 1 ~ audio1,
    Response == "Second" & Correct == 0 ~ audio2
  ))


dat_exp3_abx$voice<-substr(dat_exp3_abx$VoiceType, 1, 8)
dat_exp3_abx$voice<-as.factor(dat_exp3_abx$voice)

## Raw performance:

sum(dat_exp3_abx$Correct, na.rm=TRUE)/1581

## GLMM:

m_exp3_2afc_1 <- glmer(Correct~1+(1|Participant.Public.ID)+(1|voice),
                       data=dat_exp3_abx, family = binomial(link = "logit"), 
                       control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=60e5)))
summary(m_exp3_2afc_1)

