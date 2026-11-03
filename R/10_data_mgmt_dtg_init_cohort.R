# creating "initiation cohort" of people who initiate ART after their country's DTG adoption

library(data.table)

filepath_source <- "C:/ISPM/Data/SolidarMed/source"
filepath_processed <- "C:/ISPM/Data/SolidarMed/processed"

load(file=file.path(filepath_source,"tblBAS.RData"))
load(file=file.path(filepath_source,"tblCENTER.RData"))
load(file=file.path(filepath_processed,"tblART_agg.RData"))

# country DTG adoption dates
LES_DTG_ADOPT_D <- as.Date("2018-11-01")
MOZ_DTG_ADOPT_D <- as.Date("2019-05-01")
ZIM_DTG_ADOPT_D <- as.Date("2019-05-01")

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
DT[,`:=`(district=factor(district,levels=c("Butha-Buthe","Mokhotlong","Ancuabe","Chiure","Bikita","Zaka")),program=factor(program))]
DT[,year_base:=year(enrol_d)]

DT <- DT[!is.na(center_enrol)]   # removing individuals with no declared clinic

# appending DTG adoption dates, by country
DT[,dtg_adopt_d:=as.Date(NA)]
DT[program=="SMARTLES",dtg_adopt_d:=LES_DTG_ADOPT_D]
DT[program=="SMARTMOZ",dtg_adopt_d:=MOZ_DTG_ADOPT_D]
DT[program=="SMARTZIM",dtg_adopt_d:=ZIM_DTG_ADOPT_D]

# sex
DT[,sex:=factor(sex,levels=c(1,2),labels=c("Male","Female"))]

# age
DT[,age_base:=as.numeric(enrol_d-birth_d)/365.25]

# appending first regimen (should correspond to enrol_d!)
setorder(tblART_agg,"patient","start")
DT <- tblART_agg[,.(patient,start,dtg_ind=as.numeric(grepl("DTG",regimen)))][DT,on="patient",mult="first"]
DT <- DT[!is.na(start)]   # a small number of individuals do not show up in the ART table, excluding them
stopifnot(DT[,all(start==enrol_d)])
DT[,start:=NULL]

# years between DTG adoption and ART initiation
DT[,delta_init:=as.numeric(enrol_d-dtg_adopt_d)/365.25]

# restricting to individuals initiating ART after DTG adoption
DT <- DT[delta_init>=0]

# restricting to individuals aged 16 or above
DT <- DT[age_base>=16]

# single age-sex variable at ART initiation
DT[,sex_age_cat:=paste0(sex," ",cut(age_base,c(16,45,Inf),right=FALSE))]
DT[sex=="Male",sex_age_cat:="Male"]
DT[,sex_age_cat:=factor(sex_age_cat,levels=c("Male","Female [16,45)","Female [45,Inf)"))]

# saving
DT <- DT[,.(patient,program,district,sex,age_base,sex_age_cat,delta_init,dtg_ind)]
save(DT,file=file.path(filepath_processed,"DTG_init_cohort.RData"))
