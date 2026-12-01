library(data.table)
library(tableone)
library(writexl)

filepath_processed <- "C:/ISPM/Data/SolidarMed/processed"
filepath_tables <- "C:/ISPM/HomeDir/SolidarMed report/Output/Tables"

load(file=file.path(filepath_processed,"DTG_init_cohort.RData"))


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

DT[,`:=`(age_base_cat=cut(age_base,breaks=c(16,30,40,50,70,Inf),right=FALSE),
         dtg_ind=factor(dtg_ind))]

tab <- CreateTableOne(vars=c("sex","age_base_cat","age_base","dtg_ind"),strata="district",test=FALSE,addOverall=TRUE,data=DT)
tab <- print(tab,nonnormal="age_base",showAllLevels=FALSE,quote=FALSE,printToggle=FALSE,noSpaces=TRUE)
tab <- data.table(cbind(row.names(tab),tab))
cols <- names(tab)[-1]
tab[,(cols):=lapply(.SD,function(col) vapply(col,insert_commas,character(1))),.SDcols=cols]
rm(cols)

write_xlsx(tab,path=file.path(filepath_tables,"descriptive_DTG_init_cohort.xlsx"))