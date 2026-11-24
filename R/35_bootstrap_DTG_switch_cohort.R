# Royston-Parmar models for switching to DTG, by district, and by sex/age within districts
# bootstrap sampling, estimating delay in reaching uptake thresholds

library(data.table)
library(tictoc)
library(rstpm2)
library(readxl)
library(fastDummies)

filepath_load <- "C:/ISPM/Data/SolidarMed/processed"
filepath_save <- "C:/ISPM/Data/SolidarMed/output"

load(file=file.path(filepath_load,"DTG_switch_cohort.RData"))

tic()

N_boot <- 1000

set.seed(123410)
fup_grid <- seq(0,7,by=1/365.25)[-1]

list_out <- list()

########## absolute probabilities by district within countries
# 10 iterations (doing all countries) = 1 minute

pred_grid <- expand.grid(tstop=fup_grid,district_num=c(0,1))

# changing age/sex variable to dummy format for stpm
DT <- dummy_cols(DT,select_columns="sex_age_cat",remove_first_dummy=TRUE)
setnames(DT,c("sex_age_cat_Female [16,45)","sex_age_cat_Female [45,Inf)"),
         c("sex_age_num_2","sex_age_num_3"))

for(prog in c("SMARTLES","SMARTMOZ","SMARTZIM"))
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
    DT_temp[district%in%c("Butha-Buthe","Ancuabe","Bikita"),district_num:=0]
    DT_temp[district%in%c("Mokhotlong","Chiure","Zaka"),district_num:=1]
    stopifnot(DT_temp[,all(!is.na(district_num))])
    
    sreg <- tryCatch(
      stpm2(Surv(tstart,tstop,status)~district_num,df=5,tvc=list(district_num=3),data=DT_temp),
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

########## absolute probabilities by age/sex within districts
# 10 iterations (doing all countries) = about a minute

pred_grid <- data.table(expand.grid(tstop=fup_grid,sex_age_num_2=c(0,1),sex_age_num_3=c(0,1)))
pred_grid <- pred_grid[sex_age_num_2==0 | sex_age_num_3==0]

for(dis in DT[,levels(district)])
{
  print(dis)
  df_temp <- data.table(P0.5_male=rep(as.numeric(NA),N_boot),P0.75_male=rep(as.numeric(NA),N_boot),
                        P0.5_female_geq_45=rep(as.numeric(NA)),P0.75_female_geq_45=rep(as.numeric(NA),N_boot),
                        warn=rep(0,N_boot))
  for(i in 1:N_boot)
  {
    if(i%%10==0)
      print(i)
    DT_temp <- DT[district==dis][sample(1:.N,replace=TRUE)]
    
    sreg <- tryCatch(
      stpm2(Surv(tstart,tstop,status)~sex_age_num_2 + sex_age_num_3,df=5,
            tvc=list(sex_age_num_2=3,sex_age_num_3=3),
            data=DT_temp),
      error=function(e) {NULL}
    )
    
    if(!is.null(sreg))
    {
      pred_prob <- data.table(predict(sreg,newdata=pred_grid,type="surv",full=TRUE,se.fit=FALSE))
      pred_haz <- data.table(predict(sreg,newdata=pred_grid,type="haz",full=TRUE,se.fit=FALSE))
      pred_prob[,Estimate:=1-Estimate]
      
      X0 <- pred_prob[sex_age_num_2==1]                      # women aged 16-44
      X1 <- pred_prob[sex_age_num_2==0 & sex_age_num_3==0]   # men
      X2 <- pred_prob[sex_age_num_3==1]                     # women aged 45+
      for(thresh in c(0.5,0.75))
      {
        t0 <- X0[match(TRUE,X0[,Estimate]>thresh),tstop]  # first time above threshold
        t1 <- X1[match(TRUE,X1[,Estimate]>thresh),tstop]
        t2 <- X2[match(TRUE,X2[,Estimate]>thresh),tstop]
        df_temp[i,paste0("P",thresh,"_male"):=t0-t1]            # delay in reaching threshold for women aged 16-45 vs. male
        df_temp[i,paste0("P",thresh,"_female_geq_45"):=t0-t2]   # vs. female aged 45+
        rm(t0,t1,t2)
      }
      # 1 = negative hazards, 2 = missing probabilities, 3 = both
      if(pred_haz[,any(Estimate<0)])
        df_temp[i,warn:=1]
      if(pred_prob[,any(is.nan(Estimate))])
        df_temp[i,warn:=warn+2]
      rm(sreg,pred_prob,pred_haz,X0,X1,X2)
    }
    rm(DT_temp)
  }
  list_out[[dis]] <- df_temp
  rm(df_temp)
}
  
save(list_out,file=file.path(filepath_save,"DTG_bootstrap_switch_cohort.RData"))

toc()