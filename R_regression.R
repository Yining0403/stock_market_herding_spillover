set.seed(123)
library(dplyr)
library(ggplot2)
library(lubridate)
library(boot) 
library(dynlm)
library(zoo)
library(broom)
library(purrr)
library(lmtest)
library(sandwich)
library(readr)
library(tidyr)
library(glmnet)
library(stargazer)
library(readxl)
library(AER)


### Read CSV
markets <- c("CSI300", "SP500", "Nikkei", "HSI", "KRX100", "KLSE", "STI")
for (i in 1:7){
  path = paste0(".//", markets[[i]], "/df.csv")
  df <- read.csv(path)
  assign(paste0("df", markets[[i]]), df)
  
}

df_names <- ls(pattern = "^df")

for (nm in df_names) {
  df <- get(nm)
  if (!"Rm" %in% names(df)) next
  df <- df %>%
    mutate(
      Rm = as.numeric(Rm),
      abs_Rm = abs(Rm),
      Rm2    = Rm^2,
      Date = as.Date(Date),
      D = if_else(
        Date >= as.Date("2020-01-05") & Date <= as.Date("2023-05-05"),
        1L,
        0L
      )
    ) %>%
    filter(Date <= "2023-05-05")
  assign(nm, df, envir = .GlobalEnv)
  model <- lm(CSAD ~ abs_Rm + Rm2 + D:abs_Rm + D:Rm2, df)
  stargazer(model, type = "text")
}




### Rolling windows

herding_results <- list()

window_size <- 60

for (m in markets) {
  df <- get(paste0("df", m))
  X <- as.matrix(df[, c("CSAD", "abs_Rm", "Rm2", "D")])
  herding_detect <- rollapply(
    data = X,
    width = window_size,
    by = 1,
    align = "right",
    by.column = FALSE,
    FUN = function(w) {
      wdf <- as.data.frame(w)
      names(wdf) <- c("CSAD", "abs_Rm", "Rm2", "D")
      fit <- lm(CSAD ~ abs_Rm + Rm2, data = wdf)
      tt  <- coeftest(fit, vcov = NeweyWest(fit, lag=5, prewhite=FALSE))
      b2  <- tt["Rm2", 1]
      pval <- tt["Rm2", 4]
      c(b2 = b2, pval = pval, herd_flag = as.integer(b2 < 0 & pval < 0.1))
    },
    partial = FALSE
  )
  
  herding_detect <- as.data.frame(herding_detect)
  herding_detect$Date <- df$Date[window_size:nrow(df)]
  herding_detect$D <-  ifelse(
    herding_detect$Date >= as.Date("2020-01-05") & 
    herding_detect$Date <= as.Date("2023-05-05"),
    1L,
    0L
  )
  
  herding_results[[m]] <- herding_detect
  
  herding_ranges <- herding_detect %>%
    filter(herd_flag == 1) %>%
    mutate(
      gap = c(1, diff(Date) > 1),         # 断点（大于一天的间隔）
      group = cumsum(gap)                 # 给连续的天分组
    ) %>%
    group_by(group) %>%
    summarise(
      start = min(Date),
      end = max(Date),
      .groups = "drop"
    )
  
  p <- ggplot(herding_detect, aes(Date, b2)) + 
    geom_line() + 
    labs( title = paste("Rolling β2 (Herding Detection) -", m),
            y = "β2 estimate", x = "Date") +
    geom_rect(
      data = herding_ranges,
      aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
      fill = "grey50", alpha = 0.5, inherit.aes = FALSE)  + 
    theme_classic() +
    geom_hline(yintercept = 0, col = "red", linetype = 2)
  print(p)
}


### Causality inference
# UMP from US

us_ump <- read_excel(".//美联储资产（日）.xlsx")
us_ump <- us_ump[nrow(us_ump):1, ]
us_ump$Date <- as.Date(us_ump$Date) + 1
ggplot(us_ump, aes(x = Date, y = asset)) +
  geom_line() +
  labs(title = "US UMP", x = "Date", y = "Value") +
  theme_classic()

us_T <- read.csv(".//United States 10-Year Bond Yield Historical Data.csv")
us_T$Date <- as.Date(us_T$Date, format = "%m/%d/%Y")



for (i in 1:7) {
  df <- herding_results[[i]]

  df <- merge(df, us_ump, by = "Date", all = T, sort = T)
  df <- df[match(TRUE, !is.na(df$b2)):nrow(df), ]
  
  df <- df %>%
    mutate(asset_group = cumsum(!is.na(asset))) %>%
    group_by(asset_group) %>%
    mutate(herd_sum = sum(herd_flag)) %>%
    filter(!is.na(asset)) %>% 
    ungroup() %>%
    dplyr::select(Date, asset, herd_sum, D) %>%
    fill(herd_sum, .direction = "down")
  df <- merge(df, us_T, by = "Date", all.x = T, sort = T)
  df <- df %>%
    mutate(
      usT = Price - dplyr::lag(Price),
      FA = asset - dplyr::lag(asset)
    ) %>%
    mutate(lag_herd = dplyr::lag(herd_sum),
           lag_FA = dplyr::lag(FA),
           lag_usT = dplyr::lag(usT)) %>%
    filter(!is.na(lag_herd)) %>%
    dplyr::select(-Open, -High, -Low, -Change..)

  model1 <- lm(herd_sum ~ (lag_herd + FA + lag_FA) * D, df, vcov = vcovHC)
  model2 <- lm(herd_sum ~ (lag_herd + usT + lag_usT) * D, df, vcov = vcovHC)
  model3 <- lm(herd_sum ~ (lag_herd + FA + lag_FA + usT + lag_usT) * D, df, vcov = vcovHC)
  stargazer(model1, model2, model3, type = "text")
}



### Detecting Herding Spill Over Effect Between Asian Countries
ap_df <- list()

AP_markets <- c("CSI300", "SP500", "Nikkei", "HSI", "KRX100", "KLSE", "STI")
for (i in 1:7){
  ap_df[[i]] <- tibble(herding_results[[i]]) %>%
    rename(!!paste0(AP_markets[[i]], "herd") := herd_flag) %>%
    dplyr::select(-1, -2) %>%
    mutate(Date = as.Date(Date))
}

ap_markets <- reduce(ap_df, full_join, by = c("Date", "D"))

fill_mid_mean <- function(x){
  prev <- dplyr::lag(x)
  nxt <- dplyr::lead(x)
  repl <- rowMeans(cbind(prev, nxt), na.rm = TRUE)
  repl[is.nan(repl)] <- NA
  ifelse(is.na(x), repl, x)
}

ap_markets <- ap_markets[-c(1,2), ] %>%
  dplyr::select(Date, everything()) %>%
  mutate(across(where(is.numeric), fill_mid_mean)) %>%
  drop_na()


ap_markets <- ap_markets %>%
  mutate(
    across(
      .cols = -Date,
      .fns = list(
        lag1 = ~dplyr::lag(.x, 1),
        lag2 = ~dplyr::lag(.x, 2),
        lag3 = ~dplyr::lag(.x, 3),
        lag4 = ~dplyr::lag(.x, 4),
        lag5 = ~dplyr::lag(.x, 5),
        lag1_D = ~dplyr::lag(.x, 1)*D,
        lag2_D = ~dplyr::lag(.x, 2)*D,
        lag3_D = ~dplyr::lag(.x, 3)*D,
        lag4_D = ~dplyr::lag(.x, 4)*D,
        lag5_D = ~dplyr::lag(.x, 5)*D
      ),
      .names = "{.fn}_{.col}"
    )
  ) %>%
  dplyr::select(-lag1_D_D,
         -lag2_D_D,
         -lag3_D_D,
         -lag4_D_D,
         -lag5_D_D) %>%
  drop_na()

# LASSO with carlibrated lambda

df_a <- ap_markets[, -1]
df_a <- df_a[, c(1, 3:8, 2, 9 : ncol(df_a))]
df_a[] <- lapply(df_a, function(x) as.integer(as.numeric(x)))
set.seed(20250818)
testvar <- as.matrix(df_a[, 8:ncol(df_a)])

n <- nrow(testvar)
p <- ncol(testvar)

for (i in 1:7){
  y = as.numeric(df_a[[i]])
  p0 = mean(y)
  sigma = sqrt(p0*(1-p0))
  lambda = sigma*(1.1/sqrt(n))*qnorm(1- (.1/log(n))/(2*p))
  k = 1
  while (k < 15) {
    fit = glmnet(testvar, y, family = "binomial", alpha= 0.5 , lambda=lambda)
    p_hat <- as.numeric(predict(fit, testvar, type = "response", s = lambda))
    sda <- sqrt(mean(p_hat * (1 - p_hat))) 
    lambda <- 0.5*sda * (1.1/sqrt(n)) * qnorm(1 - (.1/log(n)) / (2*p))
    k = k + 1
    if (k == 14){
      coefs <- as.matrix(coef(fit, s = lambda))
      ba <- coefs[coefs != 0, , drop = FALSE] 
      cat("\n======== ", colnames(df_a)[i], " ========\n", sep = "")
      print(ba)
      break
    }
  }
}



### Confirm, Death, Recovery
confirm <- read.csv("./case_conform.csv",
                    check.names = FALSE)
confirm <- confirm[c(1:7), ] 
confirm_case <- pivot_longer(
  confirm,
  cols =  -`Country/Region`,
  names_to = "Date",
  values_to = "conf"
)
confirm_case <- pivot_wider(
  confirm_case,
  names_from = "Country/Region",
  values_from = "conf"
) %>%
  rename("con_CH" = "China",
         "con_US" = "US",
         "con_JA" = "Japan",
         "con_HO" = "HongKong",
         "con_KO" = "Korea, South",
         "con_MA" = "Malaysia",
         "con_SI" = "Singapore"
  )
confirm_case$Date <- as.Date(confirm_case$Date, format = "%m/%d/%Y")


death <- read.csv("./case_death.csv",
                  check.names = FALSE)
death <- death[c(1:7), ] 
death_case <- pivot_longer(
  death,
  cols =  -`Country/Region`,
  names_to = "Date",
  values_to = "conf"
)
death_case <- pivot_wider(
  death_case,
  names_from = "Country/Region",
  values_from = "conf"
) %>%
  rename("dea_CH" = "China",
         "dea_US" = "US",
         "dea_JA" = "Japan",
         "dea_HO" = "HongKong",
         "dea_KO" = "Korea, South",
         "dea_MA" = "Malaysia",
         "dea_SI" = "Singapore"
  )
death_case$Date <- as.Date(death_case$Date, format = "%m/%d/%Y")


ap_markets <- merge(ap_markets, confirm_case, by = "Date")
ap_markets <- merge(ap_markets, death_case, by = "Date")


safe_log <- function(x) (log(x+1))
ap_markets <- ap_markets %>%
  mutate(
    logc_CH = safe_log(con_CH),
    logc_US = safe_log(con_US),
    logc_JA = safe_log(con_JA),
    logc_HO = safe_log(con_HO),
    logc_KO = safe_log(con_KO),
    logc_MA = safe_log(con_MA),
    logc_SI = safe_log(con_SI),
    logd_CH = safe_log(dea_CH),
    logd_US = safe_log(dea_US),
    logd_JA = safe_log(dea_JA),
    logd_HO = safe_log(dea_HO),
    logd_KO = safe_log(dea_KO),
    logd_MA = safe_log(dea_MA),
    logd_SI = safe_log(dea_SI)
  )


ap_markets[] <- lapply(ap_markets, function(x) as.integer(as.numeric(x)))
  mutate(across())
test_CSI <- glm(CSI300herd ~ lag1_CSI300herd + lag2_CSI300herd +lag3_CSI300herd + 
            lag4_CSI300herd + lag5_CSI300herd + lag1_SP500herd + lag2_SP500herd +
            lag3_SP500herd + lag4_SP500herd + lag5_SP500herd,
            data = ap_markets,
            family = "binomial")
test_SP <- glm(SP500herd ~ lag1_CSI300herd + lag2_CSI300herd + lag3_CSI300herd +
               lag4_CSI300herd + lag5_CSI300herd + lag1_SP500herd + 
               lag3_SP500herd + lag5_SP500herd,
               data = ap_markets,
               family = "binomial")
test_Nikkei <- glm(Nikkeiherd ~ lag1_Nikkeiherd + lag5_Nikkeiherd + lag2_STIherd + 
                   lag3_STIherd + lag4_STIherd + lag5_STIherd,
               data = ap_markets,
               family = "binomial") # after car::vif(test_Nikkei) that test_Nikkei includes the original variables from LASSO selection, Nikkeilag1:5 has perfect multicolinearity, so I drop lag2:4  
test_HSI <- glm(HSIherd ~ lag1_HSIherd + lag1_KRX100herd + lag2_KRX100herd + 
                lag3_KRX100herd + lag4_KRX100herd + lag5_KRX100herd,
               data = ap_markets,
               family = "binomial")
test_KRX <- glm(KRX100herd ~ lag1_SP500herd + lag1_Nikkeiherd +
                lag2_Nikkeiherd + lag5_Nikkeiherd + lag1_KRX100herd + lag2_KRX100herd +
                lag1_D_STIherd + lag2_D_STIherd + lag5_D_STIherd,
               data = ap_markets,
               family = "binomial")
test_KLSE <- glm(KLSEherd ~ lag5_CSI300herd +  lag4_KLSEherd + lag5_KLSEherd +
                lag1_STIherd + lag2_STIherd + lag3_STIherd + lag4_STIherd + lag5_STIherd,
               data = ap_markets,
               family = "binomial")
test_STI <- glm(STIherd ~ lag1_STIherd + lag2_STIherd + lag3_STIherd + lag4_STIherd +
                lag5_STIherd,
                 data = ap_markets,
                 family = "binomial")
summary(test_CSI)
summary(test_SP)
summary(test_Nikkei)
summary(test_HSI)
summary(test_KRX)
summary(test_KLSE)
summary(test_STI)



ccf(ap_markets$CSI300herd, ap_markets$logd_CH, lag.max = 50)
ccf(ap_markets$CSI300herd, ap_markets$logc_US, lag.max = 50)
ccf(ap_markets$CSI300herd, ap_markets$logd_US, lag.max = 50)

panel_CH <- ap_markets %>%
  select(Date, CSI300herd, logc_CH, logc_US, logd_CH, logd_US)


# example weights (these are arbitrary; replace with your own trade weights etc.)
w_CH <- tibble(
  comp = c("CH", "US"),
  share0 = c(0.58, 0.42)   # example: 70% domestic, 30% exposure to US
)

# make long table of shocks by component (country)
shocks_long <- panel_CH %>%
  select(Date, logc_CH, logc_US) %>%
  pivot_longer(
    cols = starts_with("logc_"),
    names_to = "comp",
    names_pattern = "logc_(.*)",   # extract CH / US
    values_to = "g"
  )

# add lag if desired (e.g. 14-day lag)
L <- 25
shocks_long <- shocks_long %>%
  group_by(comp) %>%
  arrange(Date) %>%
  mutate(g_L = dplyr::lag(g, L)) %>%
  ungroup()

# merge weights to get weighted shocks
bartik_CH <- shocks_long %>%
  left_join(w_CH, by = "comp") %>%
  mutate(weighted = share0 * g_L) %>%
  group_by(Date) %>%
  summarise(Z_bartik = sum(weighted, na.rm = TRUE), .groups = "drop")

# merge back to main China series
panel_IV <- panel_CH %>%
  left_join(bartik_CH, by = "Date") %>%
  left_join(ap_markets, by = "Date")

iv_fit <- ivreg(
  I(CSI300herd.x == 1) ~ lag1_CSI300herd + lag2_CSI300herd +lag3_CSI300herd + 
    lag4_CSI300herd + lag5_CSI300herd + lag1_SP500herd + lag2_SP500herd +
    lag3_SP500herd + lag4_SP500herd + lag5_SP500herd |
    lag2_CSI300herd +lag3_CSI300herd + 
    lag4_CSI300herd + lag5_CSI300herd + lag1_SP500herd + lag2_SP500herd +
    lag3_SP500herd + lag4_SP500herd + lag5_SP500herd + Z_bartik,
  data = panel_IV
)

summary(iv_fit, vcov = NeweyWest(iv_fit, lag = 20))
summary(iv_fit, diagnostics = TRUE)
  