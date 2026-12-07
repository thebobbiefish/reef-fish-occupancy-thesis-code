## =============================================================================
## Original thesis file copied from drive/code/shrink_data_ridOfduplicates.R
## Purpose : Join Samoa final and NOAA tables and drop duplicate site-species rows.
## Packages: dbplyr (and dplyr verbs)
## Paths   : historical paths (for example file.choose() or C:/Users/...) are left as they were.
##           This copy was not rewritten to use THESIS_DIR.
##           This is a portable copy; the original file was not changed.
## =============================================================================
samoa_final<-read.csv(file.choose())
samoa_noaa<-read.csv(file.choose())
samoa_noaa<-samoa_noaa[,-2]
samoa_final_noaa<-samoa_final%>%full_join(samoa_noaa,by=c("ISLAND","Depth_Bin"))
write.csv(samoa_final_noaa,file = "samoa_noaa_final.csv")
??left_join
install.packages("dbplyr")
library(dbplyr)
install.packages("dplyr")

samoa_final_noaa<-merge(samoa_final,by=c("Site","SPECIES"))
samoa_shrink<-samoa_final_noaa%>%distinct(Site,SPECIES,.keep_all=TRUE)
write.csv(samoa_shrink,file = "samoa_shrink.csv")
