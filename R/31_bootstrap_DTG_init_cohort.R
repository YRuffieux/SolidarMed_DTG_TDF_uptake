# GAM models for DTG uptake at ART initiation, by district, and by sex/age within districts
# bootstrap sampling, estimating delay in reaching uptake thresholds

library(data.table)
library(tictoc)
library(mgcv)

filepath_load <- "C:/ISPM/Data/SolidarMed/processed"
filepath_save <- "C:/ISPM/Data/SolidarMed/output"

load(file=file.path(filepath_load,"DTG_init_cohort.RData"))
stopifnot(dir.exists(filepath_save))

tic()

N_boot <- 1000

set.seed(122410)
fup_grid <- seq(0,7,by=1/365.25)


list_out <- list()

########## absolute probabilities by district within countries
# 10 iterations = 90 seconds

pred_grid <- expand.grid(delta_init=fup_grid,district=factor(c(0,1)))

for(prog in c("SMARTLES","SMARTMOZ","SMARTZIM"))
{
  print(prog)
  df_temp <- data.table(P0.5=rep(as.numeric(NA),N_boot),P0.75=rep(as.numeric(NA),N_boot),warn=rep(0,N_boot))
  for(i in 1:N_boot)
  {
    if(i%%10==0)
      print(i)
    DT_temp <- DT[program==prog][sample(1:.N,replace=TRUE)]
    DT_temp[,district_num:=as.numeric(NA)]
    DT_temp[district%in%c("Butha-Buthe","Ancuabe","Bikita"),district_num:=0]
    DT_temp[district%in%c("Mokhotlong","Chiure","Zaka"),district_num:=1]
    DT_temp[,district:=factor(district_num)]
    DT_temp[,district_num:=NULL]
    
    warning_flag <- 0
    
    greg <- tryCatch(
      withCallingHandlers(
        gam(dtg_ind ~ s(delta_init, by=district, k=5) + district, family=binomial(link="logit"), data=DT_temp),
        warning = function(w) {
          warning_flag <<- 1
        }
      ),
      error=function(e){NULL}
    )
    
    if(!is.null(greg))
    {
      if(warning_flag==1)   # possibly convergence issues
        df_temp[i,warn:=1]  
      
      pred_prob <- data.table(pred_grid)
      pred_prob[,Estimate:=plogis(predict(greg,newdata=pred_grid,type="link",se.fit=FALSE))]
      X0 <- pred_prob[district==0]
      X1 <- pred_prob[district==1]
      for(thresh in c(0.5,0.75))
      {
        t0 <- X0[match(TRUE,X0[,Estimate]>thresh),delta_init]  # first time above threshold
        t1 <- X1[match(TRUE,X1[,Estimate]>thresh),delta_init]
        df_temp[i,paste0("P",thresh):=t1-t0]   # delay in reaching threshold, district 1 vs. 0 (in years)
        rm(t0,t1)
      }
      rm(greg,pred_prob,X0,X1)
    }
    rm(DT_temp)
  }
  list_out[[prog]] <- df_temp
  rm(df_temp)
}
#### by sex/age within districts
# delay in DTG uptake for women aged 15-44 compared with 1) men, 2) women aged 45+
# 10 iterations (all districts) = 3-4 minutes

pred_grid <- expand.grid(delta_init=fup_grid,
                         sex_age_cat=factor(DT[,levels(sex_age_cat)]))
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
    
    warning_flag <- 0
    
    greg <- tryCatch(
      withCallingHandlers(
        gam(dtg_ind ~ s(delta_init, by=sex_age_cat, k=5) + sex_age_cat, 
            family=binomial(link="logit"), data=DT_temp),
        warning = function(w) {
          warning_flag <<- 1
        }
      ),
      error=function(e){NULL}
    )
    
    if(!is.null(greg))
    {
      if(warning_flag==1)   # possibly convergence issues
        df_temp[i,warn:=1]  
      
      pred_prob <- data.table(pred_grid)
      pred_prob[,Estimate:=plogis(predict(greg,newdata=pred_grid,type="link",se.fit=FALSE))]
      X0 <- pred_prob[sex_age_cat=="Female [16,45)"]
      X1 <- pred_prob[sex_age_cat=="Male"]
      X2 <- pred_prob[sex_age_cat=="Female [45,Inf)"]
      for(thresh in c(0.5,0.75))
      {
        t0 <- X0[match(TRUE,X0[,Estimate]>thresh),delta_init]  # first time above threshold
        t1 <- X1[match(TRUE,X1[,Estimate]>thresh),delta_init]
        t2 <- X2[match(TRUE,X2[,Estimate]>thresh),delta_init]
        df_temp[i,paste0("P",thresh,"_male"):=t0-t1]   # delay in reaching threshold for women aged 16-45 vs. male
        df_temp[i,paste0("P",thresh,"_female_geq_45"):=t0-t2]   # vs. female aged 45+
        rm(t0,t1,t2)
      }
      rm(greg,pred_prob,X0,X1,X2)
    }
    rm(DT_temp)
  }
  list_out[[dis]] <- df_temp
  rm(df_temp)
}

save(list_out,file=file.path(filepath_save,"DTG_bootstrap_init_cohort.RData"))

toc()