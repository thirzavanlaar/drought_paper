# Make new version of c4.mm1, "soildata/ergeb4c_1_2003_2020.rds"





# indexes for 2003 to 2020
alldates <- seq(from=as.Date("1961/01/01"),to=as.Date("2023/12/31"),by="day") 
yearsofinterest <- seq(from=as.Date("2003/01/01"),to=as.Date("2020/12/31"),by="day") 
ind_dwd <- which(alldates %in% yearsofinterest)

# read new data
data1 <- readRDS("data/dwd_23_corrected_dailymm/outlist_soilmm_1_7000.rds")
c4.mm1 <- data1[,ind_dwd]
saveRDS(c4.mm1, "soildata/ergeb4c_1_2003_2020_corrected.rds")
rm(data1, c4.mm1)

data2 <- readRDS("data/dwd_23_corrected_dailymm/outlist_soilmm_7001_14000.rds")
c4.mm2 <- data2[,ind_dwd]
saveRDS(c4.mm2, "soildata/ergeb4c_2_2003_2020_corrected.rds")
rm(data2, c4.mm2)


data3 <- readRDS("data/dwd_23_corrected_dailymm/outlist_soilmm_14001_21000.rds")
c4.mm3 <- data3[,ind_dwd]
saveRDS(c4.mm3, "soildata/ergeb4c_3_2003_2020_corrected.rds")
rm(data3, c4.mm3)

data4 <- readRDS("data/dwd_23_corrected_dailymm/outlist_soilmm_21001_28000.rds")
c4.mm4 <- data4[,ind_dwd]
saveRDS(c4.mm4, "soildata/ergeb4c_4_2003_2020_corrected.rds")
rm(data4, c4.mm4)


data5 <- readRDS("data/dwd_23_corrected_dailymm/outlist_soilmm_28001_35000.rds")
c4.mm5 <- data5[,ind_dwd]
saveRDS(c4.mm5, "soildata/ergeb4c_5_2003_2020_corrected.rds")
rm(data5, c4.mm5)


data6 <- readRDS("data/dwd_23_corrected_dailymm/outlist_soilmm_35001_42000.rds")
c4.mm6 <- data6[,ind_dwd]
saveRDS(c4.mm6, "soildata/ergeb4c_6_2003_2020_corrected.rds")
rm(data6, c4.mm6)


data7 <- readRDS("data/dwd_23_corrected_dailymm/outlist_soilmm_42001_48503.rds")
c4.mm7 <- data7[,ind_dwd]
saveRDS(c4.mm7, "soildata/ergeb4c_7_2003_2020_corrected.rds")
rm(data7, c4.mm7)







