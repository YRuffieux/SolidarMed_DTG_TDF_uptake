# Royston-Parmer models of time to first TDF uptake, by district

library(data.table)
library(rstpm2)
library(tictoc)
library(fastDummies)

tic()

filepath_load <- "C:/ISPM/Data/SolidarMed/processed"
filepath_out <- "C:/ISPM/Data/SolidarMed/output"

load(file=file.path(filepath_load,"TDF_switch_cohort.RData"))

fup_grid <- seq(0,10,by=1/365.25)

#### absolute cumulative probabilities by districts within countries

pred_list <- list()
pred_grid <- expand.grid(tstop=fup_grid,district_num=c(0,1))

DT_temp <- DT[program=="SMARTLES"]
sreg <- stpm2(Surv(tstart,tstop,status)~1,df=5,data=DT_temp)
pred_prob <- data.table(predict(sreg,newdata=data.frame(tstop=fup_grid),type="surv",full=TRUE,se.fit=TRUE))
pred_prob[Estimate==1 & is.nan(lower) & is.nan(upper),`:=`(lower=1,upper=1)]
pred_prob <- pred_prob[,.(tstop,district=factor(1,levels=c(0,1)),Estimate=1-Estimate,lower=1-upper,upper=1-lower)]
pred_list[["SMARTLES"]] <- pred_prob
rm(DT_temp,sreg,pred_prob)

for(prog in c("SMARTMOZ","SMARTZIM"))
{
  DT_temp <- DT[program==prog]
  DT_temp[,district_num:=as.numeric(NA)]
  DT_temp[district%in%c("Ancuabe","Bikita"),district_num:=0]
  DT_temp[district%in%c("Chiure","Zaka"),district_num:=1]
  stopifnot(DT_temp[,all(!is.na(district_num))])
  
  #sreg <- stpm2(Surv(tstart,tstop,status)~district_num,df=5,tvc=list(district_num=2),data=DT_temp)
  sreg <- stpm2(Surv(tstart,tstop,status)~district_num,df=5,tvc=list(district_num=1),data=DT_temp)
  
  # predicted survival probabilities (cumulative probabilties with type="fail" leads to problems)
  pred_prob <- data.table(predict(sreg,newdata=pred_grid,type="surv",full=TRUE,se.fit=TRUE))
  pred_prob[Estimate==1 & is.nan(lower) & is.nan(upper),`:=`(lower=1,upper=1)]
  
  # switching to cumulative probability of TDF uptake
  pred_prob <- pred_prob[,.(tstop,district=factor(district_num),Estimate=1-Estimate,lower=1-upper,upper=1-lower)]
  
  pred_list[[prog]] <- pred_prob
  rm(DT_temp,sreg,pred_prob)
}

rm(pred_grid)

### everything in one object

save(pred_list,file=file.path(filepath_out,"TDF_cumulprobs_switch_cohort.RData"))

toc()