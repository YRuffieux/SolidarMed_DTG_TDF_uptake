# creating "switching cohort" of people who are on (non-TDF) ART at time of TDF adoption
# this cohort DOES NOT include invidiuals inititing ART after TDF adoption
# survival formar, t=0 correspond to date of TDF adoption

library(data.table)
library(survival)

filepath_source <- "C:/ISPM/Data/SolidarMed/source"
filepath_processed <- "C:/ISPM/Data/SolidarMed/processed"

load(file=file.path(filepath_source,"tblBAS.RData"))
load(file=file.path(filepath_source,"tblCENTER.RData"))
load(file=file.path(filepath_processed,"tblART_agg.RData"))
load(file=file.path(filepath_processed,"tblOUTCOMES.RData"))

# country TDF adoption dates
LES_TDF_ADOPT_D <- as.Date("2007-09-01")
MOZ_TDF_ADOPT_D <- as.Date("2013-01-01")
ZIM_TDF_ADOPT_D <- as.Date("2010-05-01")

DT <- tblBAS[,.(patient,program,birth_d,enrol_d,sex,center_enrol,center_last)]

# removing individuals with missing sex
DT <- DT[sex!=9]

# appending first district
#   SMARTLES: Butha-Buthe, Mokhotlong
#   SMARTMOZ: Ancuabe, Chiure
#   SMARTZIM: Bikita, Zaka
DT[is.na(center_enrol),center_enrol:=center_last]
DT[,center_last:=NULL]

DT <- merge(DT,tblCENTER[,.(center_enrol=center,district)],by="center_enrol",all.x=TRUE)
DT <- DT[district!="Mokhotlong"]   # no data prior to 2018 for Mokhotlong
DT[,`:=`(district=factor(district,levels=c("Butha-Buthe","Ancuabe","Chiure","Bikita","Zaka")),program=factor(program))]

# appending TDF adoption dates, by country
DT[,tdf_adopt_d:=fcase(program=="SMARTLES",LES_TDF_ADOPT_D,
                       program=="SMARTMOZ",MOZ_TDF_ADOPT_D,
                       program=="SMARTZIM",ZIM_TDF_ADOPT_D)]
# sex
DT[,sex:=factor(sex,levels=c(1,2),labels=c("Male","Female"))]

# age at country's TDF adoption date
DT[,age_tdf_adopt:=as.numeric(tdf_adopt_d-birth_d)/365.25]

# removing people aged below 16 at TDF adoption date
DT <- DT[age_tdf_adopt>=16]

# censor date
DT <- merge(DT,tblOUTCOMES[,.(patient,rev_outcome_d)],by="patient")

# removing individuals who initiate ART after date of country's TDF adoption
DT <- DT[enrol_d<tdf_adopt_d]

# removing individuals who leave the study prior to TDF introduction
DT <- DT[rev_outcome_d>tdf_adopt_d]

# date of first TDF regimen for each individual (if received)
DT <- tblART_agg[grepl("TDF",regimen),.(patient,first_tdf_d=start)][DT,on="patient",mult="first"]

# removing individuals who initiaited TDF prior to country-wide TDF adoption
DT <- DT[is.na(first_tdf_d) | first_tdf_d>=tdf_adopt_d]

# time-to-event format in years (t=0 corresponds to date of country's TDF adoption)
DT[,`:=`(start_d=tdf_adopt_d,stop_d=pmin(rev_outcome_d,first_tdf_d,na.rm=TRUE))]
DT[,`:=`(tstart=0,tstop=as.numeric(stop_d-start_d)/365.25)]
DT[,status:=as.numeric(!is.na(first_tdf_d) & stop_d==first_tdf_d)]
DT[,`:=`(start_d=NULL,stop_d=NULL)]

# right-censoring seven years after country's TDF adoption date
DT <- data.table(survSplit(Surv(tstart,tstop,status)~.,cut=7,episode="cens",data=DT))
DT <- DT[cens==1]
DT[,cens:=NULL]

# single variable for sex + age at TDF adoption
DT[,sex_age_cat:=paste0(sex," ",cut(age_tdf_adopt,c(16,45,Inf),right=FALSE))]
DT[sex=="Male",sex_age_cat:="Male"]
DT[,sex_age_cat:=factor(sex_age_cat,levels=c("Male","Female [16,45)","Female [45,Inf)"))]

# saving
DT <- DT[,.(patient,program,district,sex,age_tdf_adopt,sex_age_cat,tstart,tstop,status)]
save(DT,file=file.path(filepath_processed,"TDF_switch_cohort.RData"))