library(readxl)
library(dplyr)


### Calculate the daily return for all component stocks and save.

markets = c("CSI300", "SP500", "Nikkei", "HSI", "KRX100", "KLSE", "STI")
for (i in seq_along(markets)){
  path1 = paste0("/Users/yiningbian/Desktop/590/", markets[[i]], "/", markets[[i]], "comp.csv")
  comp <- read.csv(path1)
  path2 = paste0("/Users/yiningbian/Desktop/590/", markets[[i]], "/delete.csv")
  delete <- read.csv(path2)
  path3 = paste0("/Users/yiningbian/Desktop/590/", markets[[i]], "/new.csv")
  new <- read.csv(path3)
  path4 = paste0("/Users/yiningbian/Desktop/590/", markets[[i]], "/inter.csv")
  inter <- read.csv(path4)
  comp <- comp %>%
    full_join(delete, by = "X") %>%
    full_join(new, by = "X") %>%
    full_join(inter, by = "X")
  if (markets[[i]] == "CSI300"){
    single <- read.csv("/Users/yiningbian/Desktop/590/CSI300/000723_close.csv")
    comp <- comp %>%
      full_join(single, by = "X")
  }
  else if (markets[[i]] == "STI"){
    single1 <- read.csv("/Users/yiningbian/Desktop/590/STI/AJBU.SG_close.csv")
    single2 <- read.csv("/Users/yiningbian/Desktop/590/STI/ME8U.SG_close.csv")
    comp <- comp %>%
      full_join(single1, by = "X") %>%
      full_join(single2 , by = "X")
  }
  rm(delete, new, inter)
  names(comp)[1] <- "Date"
  comp$Date <- as.Date(comp$Date)
  comp <- comp[1:1699, ]
  price <- comp[, -1]
  return <- diff(log(as.matrix(price)))
  return <- data.frame(Date = comp$Date[-1], return)
  path = paste0("/Users/yiningbian/Desktop/590/", markets[[i]], "/return.csv")
  write.csv(return, file = path, row.names = FALSE)
}

### Read the daily return for all component stocks and index, calculate the 
### index return

# CSI300
csi300 <- read_xlsx("/Users/yiningbian/Desktop/590/CSI300/csi300.xlsx")
return_csi <- read.csv("/Users/yiningbian/Desktop/590/CSI300/return.csv")
csi300$Date <- as.Date(csi300$Date)
csi300$Date <- csi300$Date + 1
csi300 <- csi300[nrow(csi300):1, ]
csi300 <- csi300 %>%
  mutate(return = log(index_price/dplyr::lag(index_price)))
return_csi$index <- csi300$return[-1]
return_csi$Date <- as.Date(return_csi$Date)
return_csi <- return_csi %>% inner_join(csi300, by = "Date") %>%
  dplyr::select(-index_price, -index)

# HSI
hsi <- read_xlsx("/Users/yiningbian/Desktop/590/HSI/HSI.xlsx")
return_hsi <- read.csv("/Users/yiningbian/Desktop/590/HSI/return.csv")
hsi$Date <- as.Date(hsi$Date)
return_hsi$Date <- as.Date(return_hsi$Date)
hsi <- hsi[nrow(hsi):1, ]
hsi <- hsi %>%
  mutate(return = log(index_price/dplyr::lag(index_price)))
hsi <- hsi[-1, ]
return_hsi <- inner_join(return_hsi, hsi, by = "Date") %>%
  dplyr::select(- index_price)

# KRX100
krx100 <- read_xlsx("/Users/yiningbian/Desktop/590/KRX100/KRX100.xlsx")
return_krx100 <- read.csv("/Users/yiningbian/Desktop/590/KRX100/return.csv")
krx100$Date <- as.Date(krx100$Date)
return_krx100$Date <- as.Date(return_krx100$Date)
krx100 <- krx100[nrow(krx100):1, ]
krx100 <- krx100 %>%
  mutate(return = log(Close/dplyr::lag(Close)))
krx100 <- krx100[-1, ]
return_krx100 <- inner_join(return_krx100, krx100, by = "Date") %>%
  dplyr::select(-Close)

# KLSE
klse <- read_xlsx("/Users/yiningbian/Desktop/590/KLSE/KLSE.xlsx")
return_klse <- read.csv("/Users/yiningbian/Desktop/590/KLSE/return.csv")
klse$Date <- as.Date(klse$Date)
return_klse$Date <- as.Date(return_klse$Date)
klse <- klse[nrow(hsi):1, ]
klse <- klse %>%
  mutate(return = log(Close/dplyr::lag(Close)))
klse <- klse[-1, ]
return_klse <- inner_join(return_klse, klse, by = "Date") %>%
  dplyr::select(-Close)

# STI
sti <- read_xlsx("/Users/yiningbian/Desktop/590/STI/STI.xlsx")
return_sti <- read.csv("/Users/yiningbian/Desktop/590/STI/return.csv")
sti$Date <- as.Date(sti$Date)
return_sti$Date <- as.Date(return_sti$Date)
sti <- sti[nrow(sti):1, ]
sti <- sti %>%
  mutate(return = log(Close/dplyr::lag(Close)))
sti <- sti[-1, ]
return_sti <- inner_join(return_sti, sti, by = "Date") %>%
  dplyr::select(-Close)

# SP500
sp500 <-  read.csv("/Users/yiningbian/Desktop/590/SP500/SP500.csv")
return_sp500 <- read.csv("/Users/yiningbian/Desktop/590/SP500/return.csv")
sp500 <- sp500[-c(1,2), ]
names(sp500)[names(sp500) == "Price"] <- "Date"
sp500$Date <- as.Date(sp500$Date)
return_sp500$Date <- as.Date(return_sp500$Date)
sp500$Close <- as.numeric(sp500$Close)
sp500 <- sp500 %>%
  mutate(return = log(Close/dplyr::lag(Close))) %>%
  filter(!is.na(return))
return_sp500 <- inner_join(return_sp500, sp500, by = "Date") %>%
  dplyr::select(-Close)

# Nikkei 225
nikkei225 <-  read.csv("/Users/yiningbian/Desktop/590/Nikkei/Nikkei225.csv")
return_nikkei225 <- read.csv("/Users/yiningbian/Desktop/590/Nikkei/return.csv")
nikkei225 <- nikkei225[-c(1,2), ]
names(nikkei225)[names(nikkei225) == "Price"] <- "Date"
nikkei225$Date <- as.Date(nikkei225$Date)
return_nikkei225$Date <- as.Date(return_nikkei225$Date)
nikkei225$Close <- as.numeric(nikkei225$Close)
nikkei225 <- nikkei225 %>%
  mutate(return = log(Close/dplyr::lag(Close))) %>%
  filter(!is.na(return))
return_nikkei225 <- inner_join(return_nikkei225, nikkei225, by = "Date") %>%
  dplyr::select(-Close)

### Calculate CSAD for all countries

markets_return <- list(return_csi, return_sp500, return_nikkei225, return_hsi, return_krx100, return_klse, return_sti)
CSAD_list <- lapply(markets_return, function(ret) {
  asset_cols <- 2:(ncol(ret) - 1)         # exclude Date (1) and market (last)
  mcol <- ncol(ret)                        # market column index
  
  A <- as.matrix(ret[, asset_cols, drop = FALSE])
  A <- apply(A, 2, as.numeric)            # ensure numeric
  M <- as.numeric(ret[, mcol, drop = TRUE])
  
  D <- sweep(A, 1, M, FUN = "-")          # Ri - Rm per row
  csad <- rowMeans(abs(D), na.rm = TRUE)  # mean absolute deviation
  
  data.frame(Date = ret[[1]], CSAD = csad, check.names = FALSE)
})

### Combine the final dataframe
for (i in 1:7){
  df <- tibble(Date = markets_return[[i]]$Date,
                   Rm = markets_return[[i]]$return,
                   CSAD = CSAD_list[[i]][, 2])
  write.csv(df,
            file = paste0("/Users/yiningbian/Desktop/590/", markets[i], "/df.csv"),
            row.names = F)
}


