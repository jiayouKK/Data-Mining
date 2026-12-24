#Week 2 Data Cleaning

library(tidyverse)
DATA<-read.csv("data_structuralerror.csv",skip=4,strip.white = TRUE, na.strings = c("N/A","NA","-",""))
DATA

#name of columns
#**in R, if don't use <-, it wouldn't save anything, so we have to assign*
##by base R
names(DATA)<-tolower(names(DATA))

#%>% pipe operator, to pass function directly into the data (doesn't work in base R, only dplyr, tidyverse)
##under package dplyr
DATA<-DATA%>%rename_with(str_to_lower)

#standardize the date
library(lubridate)
dmy(DATA$date)
DATA$date<-format(dmy(DATA$date),"%d/%m/%y")
##another format for date
DATA$date<-parse_date_time(DATA$date,"dmy")

#change dishwasher into lowercase
DATA$dishwasher<-tolower(DATA$dishwasher)
#can use multiple operation in one line 
#mutate - create/update the column
DATA<-DATA%>%mutate(dishwasher=str_to_lower(dishwasher))

#remove the dot/punctuation
#str_replace-replace first match, str_replace_all-replace all match
#[[:punct:]]: denote any punctuation in R
DATA<-DATA%>%mutate(dishwasher=str_replace_all(dishwasher,"[[:punct:]]",""))%>%distinct()

#keep only distinct row
#可以和上一条直接接在后面
#remove duplicate rows
DATA%>%distinct()

#separate
DATA<-DATA%>%separate(no.of.mugs.plates,c("lower","upper"),"-")
#case_when:like a if-else statement
#str_detect to detect if string have pattern, if it gives true
DATA<-DATA%>%mutate(sink=case_when(str_detect(DATA$sink.table,"sink")==TRUE~"yes",.default = "no"))
DATA<-DATA%>%mutate(table=case_when(str_detect(DATA$sink.table,"sink|both")==TRUE~"yes",.default = "no"))
DATA<-DATA%>%mutate(sink=case_when(str_detect(DATA$sink.table,"table|both")==TRUE~"yes",.default = "no"))

#换成numeric
DATA$upper<-as.numeric(DATA$upper)
DATA$lower<-as.numeric(DATA$lower)

#around换掉可以用str_replace或其他
#^:EVERTHING THAT IS NOT
DATA<-DATA%>%mutate(lower=str_replace_all(lower,"[^0-9]",""))
#is.na用来check na
#lower+upper/2 = midpoint, must be numeric
DATA<-DATA%>%mutate(number=case_when(is.na(upper)==FALSE~(lower+upper)/2,.default=lower))              

DATA%>%select(date,name, number,sink,table)                    
              