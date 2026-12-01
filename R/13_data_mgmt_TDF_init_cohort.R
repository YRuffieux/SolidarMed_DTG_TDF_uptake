# creating "initiation cohort" of people who initiate ART after their country's TDF adoption

library(data.table)

filepath_source <- "C:/ISPM/Data/SolidarMed/source"
filepath_processed <- "C:/ISPM/Data/SolidarMed/processed"

load(file=file.path(filepath_source,"tblBAS.RData"))
load(file=file.path(filepath_source,"tblCENTER.RData"))
load(file=file.path(filepath_processed,"tblART_agg.RData"))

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
DT[,year_base:=year(enrol_d)]

DT <- DT[!is.na(center_enrol)]   # removing individuals with no declared clinic

# appending TDF adoption dates, by country
DT[,tdf_adopt_d:=fcase(program=="SMARTLES",LES_TDF_ADOPT_D,
                       program=="SMARTMOZ",MOZ_TDF_ADOPT_D,
                       program=="SMARTZIM",ZIM_TDF_ADOPT_D)]

# sex
DT[,sex:=factor(sex,levels=c(1,2),labels=c("Male","Female"))]

# age
DT[,age_base:=as.numeric(enrol_d-birth_d)/365.25]

# appending first regimen (should correspond to enrol_d!)
setorder(tblART_agg,"patient","start")
DT <- tblART_agg[,.(patient,start,tdf_ind=as.numeric(grepl("TDF",regimen)))][DT,on="patient",mult="first"]
DT <- DT[!is.na(start)]   # a small number of individuals do not show up in the ART table, excluding them
stopifnot(DT[,all(start==enrol_d)])
DT[,start:=NULL]

# years between TDF adoption and ART initiation
DT[,delta_init:=as.numeric(enrol_d-tdf_adopt_d)/365.25]

# restricting to individuals initiating ART within seven years of TDF adoption
# -> this will remove all individuals from Mokhotlong district
DT <- DT[delta_init>=0 & delta_init<=7]

# restricting to individuals aged 16 or above
DT <- DT[age_base>=16]

# saving
DT <- DT[,.(patient,program,district,sex,age_base,delta_init,tdf_ind)]
save(DT,file=file.path(filepath_processed,"TDF_init_cohort.RData"))
