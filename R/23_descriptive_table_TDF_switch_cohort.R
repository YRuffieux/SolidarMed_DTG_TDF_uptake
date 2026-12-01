library(data.table)
library(tableone)
library(writexl)

filepath_processed <- "C:/ISPM/Data/SolidarMed/processed"
filepath_tables <- "C:/ISPM/HomeDir/SolidarMed report/Output/Tables"

load(file=file.path(filepath_processed,"TDF_switch_cohort.RData"))

insert_commas <- function(x) # function to add commas for thousands
{
  if(x=="" || grepl("\\[",x)) return(x)
  if(grepl(" ",x))
  {
    a <- sub(" .*","",x)
    b <- sub("^[^ ]+ ", "", x)
    a <- format(as.numeric(a),big.mark=",")
    out <- paste0(a," ",b)
  } else{
    out <- format(as.numeric(x),big.mark=",")
  }
  out
}

DTu <- unique(DT,by="patient")
DTu[,age_tdf_adopt_cat:=cut(age_tdf_adopt,breaks=c(16,30,40,50,70,Inf),right=FALSE)]

tab <- CreateTableOne(vars=c("sex","age_tdf_adopt_cat","age_tdf_adopt"),strata="district",test=FALSE,addOverall=TRUE,data=DTu)
tab <- print(tab,nonnormal="age_tdf_adopt",showAllLevels=FALSE,quote=FALSE,printToggle=FALSE,noSpaces=TRUE)
tab <- data.table(cbind(row.names(tab),tab))
cols <- names(tab)[-1]
tab[,(cols):=lapply(.SD,function(col) vapply(col,insert_commas,character(1))),.SDcols=cols]
rm(cols)

write_xlsx(tab,path=file.path(filepath_tables,"descriptive_TDF_switch_cohort.xlsx"))