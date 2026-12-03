# Royston-Parmar models for switching to TDF, by district, and by sex/age within districts
# bootstrap sampling, estimating delay in reaching uptake thresholds

library(data.table)
library(tictoc)
library(rstpm2)
library(readxl)
library(fastDummies)

filepath_load <- "C:/ISPM/Data/SolidarMed/processed"
filepath_save <- "C:/ISPM/Data/SolidarMed/output"

load(file=file.path(filepath_load,"TDF_switch_cohort.RData"))

tic()

N_boot <- 1000

set.seed(123410)
fup_grid <- seq(0,10,by=1/365.25)[-1]

list_out <- list()

########## absolute probabilities by district within countries

pred_grid <- expand.grid(tstop=fup_grid,district_num=c(0,1))

for(prog in c("SMARTMOZ","SMARTZIM"))
{
  print(prog)
  df_temp <- data.table(P0.5=rep(as.numeric(NA),N_boot),P0.75=rep(as.numeric(NA),N_boot),
                        warn=rep(0,N_boot))
  for(i in 1:N_boot)
  {
    if(i%%10==0)
      print(i)
    DT_temp <- DT[program==prog][sample(1:.N,replace=TRUE)]
    DT_temp[,district_num:=as.numeric(NA)]
    DT_temp[district%in%c("Ancuabe","Bikita"),district_num:=0]
    DT_temp[district%in%c("Chiure","Zaka"),district_num:=1]
    stopifnot(DT_temp[,all(!is.na(district_num))])
    
    sreg <- tryCatch(
      stpm2(Surv(tstart,tstop,status)~district_num,df=5,tvc=list(district_num=1),data=DT_temp),
      error=function(e) {NULL}
    )
    
    if(!is.null(sreg))
    {
      pred_prob <- data.table(predict(sreg,newdata=pred_grid,type="surv",full=TRUE,se.fit=FALSE))
      pred_haz <- data.table(predict(sreg,newdata=pred_grid,type="haz",full=TRUE,se.fit=FALSE))
      pred_prob[,Estimate:=1-Estimate]
      
      X0 <- pred_prob[district_num==0]
      X1 <- pred_prob[district_num==1]
      for(thresh in c(0.5,0.75))
      {
        t0 <- X0[match(TRUE,X0[,Estimate]>thresh),tstop]  # first time above threshold
        t1 <- X1[match(TRUE,X1[,Estimate]>thresh),tstop]
        df_temp[i,paste0("P",thresh):=t1-t0]   # delay in reaching threshold, district 1 vs. 0 (in years)
        rm(t0,t1)
      }
      # 1 = negative hazards, 2 = missing probabilities, 3 = both
      if(pred_haz[,any(Estimate<0)])
        df_temp[i,warn:=1]
      if(pred_prob[,any(is.nan(Estimate))])
        df_temp[i,warn:=warn+2]
      rm(sreg,pred_prob,pred_haz,X0,X1)
    }
    rm(DT_temp)
  }
  list_out[[prog]] <- df_temp
  rm(df_temp)
}
  
save(list_out,file=file.path(filepath_save,"TDF_bootstrap_switch_cohort.RData"))

toc()