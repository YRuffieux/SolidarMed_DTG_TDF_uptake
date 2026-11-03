# Royston-Parmer models of time to first DTG uptake, by district

library(data.table)
library(rstpm2)
library(tictoc)
library(fastDummies)

tic()

filepath_load <- "C:/ISPM/Data/SolidarMed/processed"
filepath_out <- "C:/ISPM/Data/SolidarMed/output"

load(file=file.path(filepath_load,"DTG_switch_cohort.RData"))

fup_grid <- seq(0,7,by=1/365.25)

#### absolute cumulative probabilities by districts within countries

pred_list <- list()
pred_grid <- expand.grid(tstop=fup_grid,district_num=c(0,1))

for(prog in c("SMARTLES","SMARTMOZ","SMARTZIM"))
{
  DT_temp <- DT[program==prog]
  DT_temp[,district_num:=as.numeric(NA)]
  DT_temp[district%in%c("Butha-Buthe","Ancuabe","Bikita"),district_num:=0]
  DT_temp[district%in%c("Mokhotlong","Chiure","Zaka"),district_num:=1]
  stopifnot(DT_temp[,all(!is.na(district_num))])
  
  sreg <- stpm2(Surv(tstart,tstop,status)~district_num,df=6,tvc=list(district_num=3),data=DT_temp)
  
  # predicted survival probabilities (cumulative probabilties with type="fail" leads to problems)
  pred_prob <- data.table(predict(sreg,newdata=pred_grid,type="surv",full=TRUE,se.fit=TRUE))
  pred_prob[Estimate==1 & is.nan(lower) & is.nan(upper),`:=`(lower=1,upper=1)]

  
  # switching to cumulative probability of DTG uptake
  pred_prob <- pred_prob[,.(tstop,district=factor(district_num),Estimate=1-Estimate,lower=1-upper,upper=1-lower)]
  
  pred_list[[prog]] <- pred_prob
  rm(DT_temp,sreg,pred_prob)
}

save(pred_list,file=file.path(filepath_out,"DTG_cumulprobs_switch_cohort.RData"))
rm(pred_grid,pred_list)

#### cumulative probability differences

pred_list <- list()
pred_grid <- expand.grid(tstop=fup_grid,district_num=0,sex=factor(c("Male", "Female"),levels=c("Male","Female")),age_group_current=factor(1:5,levels=1:5))

for(prog in c("SMARTLES","SMARTMOZ","SMARTZIM"))
{
  DT_temp <- DT[program==prog]
  DT_temp[,district_num:=as.numeric(NA)]
  DT_temp[district%in%c("Butha-Buthe","Ancuabe","Bikita"),district_num:=0]
  DT_temp[district%in%c("Mokhotlong","Chiure","Zaka"),district_num:=1]
  stopifnot(DT_temp[,all(!is.na(district_num))])
  
  sreg <- stpm2(Surv(tstart,tstop,status)~district_num + sex + age_group_current, df=6, tvc=list(district_num=3), data=DT_temp)
  pred_diff <- data.table(predict(sreg,newdata=pred_grid,type="meansurvdiff",var="district_num",full=TRUE,se.fit=TRUE))
  
  # switching to cumulative probability of DTG uptake
  pred_diff <- pred_diff[,.(tstop,Estimate=-Estimate,lower=-upper,upper=-lower)]
  
  pred_list[[prog]] <- pred_diff
  rm(DT_temp,sreg,pred_diff)
}

save(pred_list,file=file.path(filepath_out,"DTG_cumulprobdiffs_switch_cohort.RData"))
rm(pred_grid,pred_list)


########### absolute cumulative probabilities by sex within districts

pred_list <- list()
pred_grid <- data.table(expand.grid(tstop=fup_grid,sex_age_num_2=c(0,1),sex_age_num_3=c(0,1)))
pred_grid <- pred_grid[sex_age_num_2==0 | sex_age_num_3==0]

# changing age/sex variable to dummy format for stpm
DT <- dummy_cols(DT,select_columns="sex_age_cat",remove_first_dummy=TRUE)
setnames(DT,c("sex_age_cat_Female [16,45)","sex_age_cat_Female [45,Inf)"),
         c("sex_age_num_2","sex_age_num_3"))

DT[,sex_num:=as.numeric(sex)-1]

for(dis in DT[,levels(district)])
{
  sreg <- stpm2(Surv(tstart,tstop,status)~sex_age_num_2 + sex_age_num_3,df=5,
                tvc=list(sex_age_num_2=3,sex_age_num_3=3),
                data=DT[district==dis])
  
  # predicted survival probabilities (cumulative probabilties with type="fail" leads to problems)
  pred_prob <- data.table(predict(sreg,newdata=pred_grid,type="surv",full=TRUE,se.fit=TRUE))
  pred_prob[Estimate==1 & is.nan(lower) & is.nan(upper),`:=`(lower=1,upper=1)]
  stopifnot(pred_prob[,all(!is.nan(lower) & !is.nan(upper))])
  
  # back to factor variable
  pred_prob[,sex_age_cat:="Male"]
  pred_prob[sex_age_num_2==1,sex_age_cat:="Female [16,45)"]
  pred_prob[sex_age_num_3==1,sex_age_cat:="Female [45,Inf)"]
  pred_prob[,sex_age_cat:=factor(sex_age_cat,levels=c("Male","Female [16,45)","Female [45,Inf)"))]
  
  # switching to cumulative probability of DTG uptake
  pred_prob <- pred_prob[,.(tstop,sex_age_cat,Estimate=1-Estimate,lower=1-upper,upper=1-lower)]
  
  pred_list[[dis]] <- pred_prob
  rm(sreg,pred_prob)
}

save(pred_list,file=file.path(filepath_out,"DTG_cumulprobs_switch_cohort_by_sex_age_within_districts.RData"))
rm(pred_list)

toc()