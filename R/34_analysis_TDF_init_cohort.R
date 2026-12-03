# GAM models for TDF uptake at ART initiation
# - by district within countries

library(data.table)
library(tictoc)
library(mgcv)
library(emmeans)
library(readxl)

tic()

filepath_load <- "C:/ISPM/Data/SolidarMed/processed"
filepath_out <- "C:/ISPM/Data/SolidarMed/output"

load(file=file.path(filepath_load,"TDF_init_cohort.RData"))

fup_grid <- seq(0,10,by=1/365.25)

pred_list <- list()

########## absolute probabilities

pred_grid <- expand.grid(delta_init=fup_grid,district=factor(c(0,1)))

### no separation by district for SMARTLES
DT_temp <- DT[program=="SMARTLES"]
greg <- gam(tdf_ind ~ s(delta_init,k=5), family=binomial(link="logit"), data=DT_temp)
pred_prob <- predict(greg,newdata=data.frame(delta_init=fup_grid),type="link",se.fit=TRUE)
pred_prob <- data.table(Estimate=c(pred_prob$fit),SE=c(pred_prob$se.fit))
pred_prob[,`:=`(delta_init=fup_grid,district=factor(0,levels=c(0,1)),Estimate=plogis(Estimate),lower=plogis(Estimate-qnorm(0.975)*SE),upper=plogis(Estimate+qnorm(0.975)*SE))]
pred_prob[,SE:=NULL]
pred_list[["SMARTLES"]] <- pred_prob
rm(greg,pred_prob,DT_temp)

for(prog in c("SMARTMOZ","SMARTZIM"))
{
  DT_temp <- DT[program==prog]
  DT_temp[,district_num:=as.numeric(NA)]
  DT_temp[district%in%c("Ancuabe","Bikita"),district_num:=0]
  DT_temp[district%in%c("Chiure","Zaka"),district_num:=1]
  DT_temp[,district:=factor(district_num)]
  DT_temp[,district_num:=NULL]
  
  greg <- gam(tdf_ind ~ s(delta_init, by=district, k=5) + district, family=binomial(link="logit"), data=DT_temp)
  
  pred_prob <- predict(greg,newdata=pred_grid,type="link",se.fit=TRUE)
  pred_prob <- data.table(Estimate=c(pred_prob$fit),SE=c(pred_prob$se.fit))
  pred_prob[,`:=`(Estimate=plogis(Estimate),lower=plogis(Estimate-qnorm(0.975)*SE),upper=plogis(Estimate+qnorm(0.975)*SE))]
  pred_prob <- cbind(data.table(pred_grid,pred_prob))
  pred_prob[,SE:=NULL]
  
  pred_list[[prog]] <- pred_prob
  
  rm(greg,pred_prob,DT_temp)
}

rm(pred_grid)

### saving all in one object

save(pred_list,file=file.path(filepath_out,"TDF_probs_init_cohort.RData"))