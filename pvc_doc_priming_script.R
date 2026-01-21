# Code for tables and figures in Haddican, Tamminga, den Dikken and Wade (to appear)
# Please see README file.

library(tidyverse)
library(lme4)
library(effects)
library(MASS)

#1. BASELINE SUBDESIGN ####
data.baseline <- read.csv("baseline_subdesign_data.csv")
data.baseline <- subset(data.baseline, data.baseline$T.resp %in% c("DOC", "PD"))
data.baseline$T.resp <- factor(data.baseline$T.resp)
data.baseline$Dep <- ifelse(data.baseline$T.resp=="DOC", 1, 0)

# COUNTS BY CONDITION (TABLE 1A).  
table(data.baseline$P.resp, data.baseline$T.resp)

# BASELINE SUBDESIGN MODEL FOR FIGURE 4.  
mod.baseline <- glmer(Dep ~
                        P.resp +
                        (1|Participant)+
                        (1|T.verb),
                        data.baseline, 
                        family="binomial"
)
summary(mod.baseline)

# LIKELIHOOD RATIO TEST
mod.null <- glmer(Dep ~
                    1 +
                    (1|Participant)+
                    (1|T.verb),
                    data.baseline, 
                    family="binomial"
)
summary(mod.null)
anova(mod.baseline, mod.null)

# FIGURE 4
ef<-effect("P.resp", mod.baseline)
ef.df<-as.data.frame(ef)

ggplot(ef.df, aes(P.resp, fit)) + 
  geom_point() +
  geom_errorbar(aes(ymin = fit - 1.96*se, ymax = fit + 1.96*se), width = 0.1) + 
  labs(x = "P.resp", y = "Estimated probability of a DOC response in target") +
  xlab("Prime") +
  coord_cartesian(ylim = c(0, 1), expand = TRUE) +
  theme(text = element_text(size=13))

#2. PARTICLE VERB SUBDESIGN ####
data.pv <- read.csv("particle_verb_subdesign_data.csv")
data.pv <- subset(data.pv, data.pv$T.resp %in% c("DOC", "PD"))# I.e. this doesn't include "other" responses.
data.pv$T.resp <- factor(data.pv$T.resp)
data.pv$Dep <- ifelse(data.pv$T.resp=="DOC", 1, 0)

# COUNTS BY CONDITION (TABLE 1B).  
table(data.pv$P.resp, data.pv$T.resp)

# PARTICLE VERB SUBDESIGN MODEL FOR FIGURE 5.  
mod.pv <- glmer(Dep ~ 
                  P.resp +
                  (1|T.verb)+
                  (1|Participant),
                  data.pv, 
                  family="binomial"
)                     
summary(mod.pv)

# LIKELIHOOD RATIO TEST
mod.null <- glmer(Dep ~
                    1 +
                    (1|T.verb)+
                    (1|Participant),
                    data.pv, 
                    family="binomial"
)                     
anova(mod.null, mod.pv)

# FIGURE 5
ef<-effect("P.resp", mod.pv)
ef.df<-as.data.frame(ef)
levels(ef.df$P.resp) <- c("Non-PVC", "PVC", "NA") #"control" or "non-PV"

level_order <- c("PVC", "Non-PVC", "NA")
ggplot(ef.df, aes(P.resp, fit)) + 
  geom_point(aes(x=factor(P.resp, level = level_order))) +
  geom_errorbar(aes(ymin = fit - 1.96*se, ymax = fit + 1.96*se), width = 0.1) + 
  labs(x = "P.resp", y = "Estimated probability of a DOC response in target") +
  xlab("Prime") +
  coord_cartesian(ylim = c(0, 1), expand = TRUE) +
  theme(text = element_text(size=13))

#3. SINGLE MODEL ANALYSIS ###
data_combined <- rbind(data.baseline, data.pv)
data_combined$P.resp <- as.factor(data_combined$P.resp)

#set up contrast coding
ordena <- c("PD", "DOC", "PV", "other")
data_combined$P.resp <- factor(data_combined$P.resp,levels=ordena)
contrasts(data_combined$P.resp) <- contr.sdif(4)

#check
contrasts(data_combined$P.resp)

#MODEL
mod.combined <- glmer(Dep ~
                        P.resp +
                        (1|Participant)+
                        (1|T.verb),
                        data_combined, 
                        family="binomial"
)
summary(mod.combined)
