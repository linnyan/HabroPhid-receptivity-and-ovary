
library(lme4)
library(ggplot2)
library(car)
library(factoextra)
library(MASS)
library(viridis) 
library(plotly)
library(plyr)
library(export)

### mating rate in habro and phids ----
otio=read.csv("otio_trial.csv")
summary(otio)
otio$mature = ifelse(otio$female_age < 0, 'imm', 'mat')
otio$sp = as.factor(otio$sp)
otio_mat = subset(otio, mature == "mat")
otio_court = subset(otio, court == 1)
otio_court_mat = subset(otio_mat, court == 1)
summary(otio_court_mat)
ggplot(data = otio_court_mat, aes(x = female_age, y = cop,color = sp)) + #geom_point()+
  geom_jitter(height = 0.05,alpha = 0.7,size = 2)+
  geom_smooth(method = "glm",
              method.args=list(family="binomial"))+
  theme_classic()+scale_color_manual(values=c( "#D55E00","#009E73"))
graph2ppt(file = "cp both sp mature.pptx",width = 10,height = 3)
graph2ppt(file = "cp both sp mature tall.pptx",width = 10,height = 6)
otio_habro = subset(otio_court, sp == "form")
otio_phid = subset(otio_court, sp == "otio")

#not comparing under the same model because of sample size differences
mod_f = glm(cop~female_age,data = otio_f, family = binomial(link = 'logit'))
Anova(mod_f)
qqPlot(resid(mod_f))
confint(mod_f)#0.5:16.3277 22.555

mod_o = glm(cop~female_age,data = otio_o, family = binomial(link = 'logit'))
Anova(mod_o)
qqPlot(resid(mod_o))
confint(mod_o)#0.5: -5.4611 9.6265

#Extract coefficients for CI estimates at y=0.5
coef_estimates = coef(mod_o)
beta_0 = coef_estimates["(Intercept)"]
beta_1 = coef_estimates["female_age"]
threshold_x = -beta_0 / beta_1
print(paste("Threshold (x at P=0.5):", threshold_x))
threshold_formula = "-(Intercept) / female_age"
threshold_ci = deltaMethod(mod_o, threshold_formula)
print(threshold_ci)


###(H.formosus)young/old female and preference ----
total = read.csv("total duration.csv")
summary(total)
total_mat = subset(total, f_age>0)
total_old = subset(total_mat, f_age > 20)#see receptivity and age plot for why 20
total_young = subset(total_mat, f_age <= 20)
total_old$old = "old"
total_young$old = "young"
total_mat = rbind(total_old,total_young)
total_mat_vib = subset(total_mat, vib_mean>0)#need to at least proceed to second phase
colnames(total_mat)
total_mat$cop_factor = as.factor(total_mat$cop)
total_mat_intro = subset(total_mat, intro_mean<150)

#overall visuals
ggplot(data = total_mat_intro, aes(x = old, y = vib_mean,fill = cop_factor))+
  geom_boxplot()+theme_classic()#duration of vibration not times of vibration

ggplot(data = total_mat, aes(x = old, y = vib_mean,fill = old))+
  geom_boxplot(alpha = .7)+theme_classic()+scale_fill_manual(values=c( "#0072B2", "#E69F00"))

ggplot(data = total_mat_intro, aes(x = old, y = intro_mean,fill = cop_factor))+
  geom_boxplot()+theme_classic()
ggplot(data = total_mat, aes(x = old, y = intro_mean,fill = old))+
  geom_boxplot(alpha = .7)+theme_classic()+scale_fill_manual(values=c( "#0072B2", "#E69F00"))


ggplot(data = total_mat, aes(x = old, y = cop_lat,fill = old))+
  geom_boxplot(alpha = .7)+theme_classic()+scale_fill_manual(values=c( "#0072B2", "#E69F00"))


#logistic regression for cop
mod_cp0 = glm(cop~1,data = total_mat_intro,
              family = binomial(link = 'logit'))
mod_cpfull = glm(cop~old*vib_mean*intro_mean,data = total_mat_intro,
              family = binomial(link = 'logit'))
mod_cp1 = glm(cop~old*vib_mean+old*intro_mean,data = total_mat_intro,
             family = binomial(link = 'logit'))
summary(mod_cp1)

mod_cp2 = glm(cop~vib_mean+old*intro_mean,data = total_mat_intro,
              family = binomial(link = 'logit'))
summary(mod_cp2)

mod_cp3 = glm(cop~vib_mean+intro_mean+old,data = total_mat_intro,
              family = binomial(link = 'logit'))
summary(mod_cp3)

mod_cp4 = glm(cop~vib_mean,data = total_mat_intro,
              family = binomial(link = 'logit'))
summary(mod_cp4)
mod_cp5 = glm(cop~old,data = total_mat_intro,
              family = binomial(link = 'logit'))
summary(mod_cp5)

AIC(mod_cp0,mod_cpfull,mod_cp1,mod_cp2,mod_cp3,mod_cp4,mod_cp5)#mod2
Anova(mod_cp2,type = "III")

#plot multimodal phase with copulation success
ggplot(data = total_mat_intro, aes(x = vib_mean, y = cop, color = old))+
  geom_jitter(height = 0.02)+
  geom_smooth(method = "glm",method.args=list(family="binomial"))+
  theme_classic()+scale_color_manual(values=c( "#0072B2", "#E69F00"))
graph2ppt(file = "cp youngold vib log.pptx",width = 10,height = 6)

#plot intro phase with copulation success
ggplot(data = total_mat_intro, aes(x = intro_mean, y = cop, color = old))+
  geom_jitter(height = 0.02)+
  geom_smooth(method = "glm",method.args=list(family="binomial"))+
  theme_classic()+scale_color_manual(values=c( "#0072B2", "#E69F00"))
summary(total_mat_intro)
graph2ppt(file = "cp youngold intro log.pptx",width = 10,height = 6)

### ovary size and vitellogenesis ----

ovary = read.csv("abdomen scan.csv")
summary(ovary)
ovary$sp = as.factor(ovary$sp)
#remove outlier
ovary = subset(ovary, ratio <0.1)#
ggplot(data=ovary, aes(x=age,y = ratio,color = sp))+
  geom_point(size = 3)+geom_smooth(method = "lm")+
  theme_classic()+scale_color_manual(values=c( "#D55E00","#009E73"))
graph2ppt(file = "cp ovi.pptx",width = 10,height = 6)
mod_ovary = lm(ratio~age+sp, data = ovary)
summary(mod_ovary)
Anova(mod_ovary,type = "II")
qqPlot(resid(mod_ovary))

# O2 and age
ovary_hab = subset(ovary, sp == "form")
ggplot(data=ovary_hab, aes(x=age,y = O2,color = sp))+
  geom_point(size = 3)+geom_smooth(method = "glm",method.args=list(family="binomial"))+
  theme_classic()+scale_color_manual(values=c( "#D55E00","#009E73"))
graph2ppt(file = "cp o2 age.pptx",width = 5,height = 3)