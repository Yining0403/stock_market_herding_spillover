library(readxl)
library(dplyr)
library(lubridate)
library(stringr)
com <- read_xlsx("/Users/yiningbian/Desktop/STI.GI-成分及权重-20250810.xlsx")
rem <- read_xlsx("/Users/yiningbian/Desktop/STI.GI-成分进出记录-20250810.xlsx") %>% 
  mutate(
    across(everything(), ~if(is.character(.x)) str_squish(.x) else .x),
    `纳入/剔除` = str_squish(as.character(`纳入/剔除`)),
    代码 = str_squish(as.character(代码)),
    日期 = coalesce(suppressWarnings(ymd(日期, quiet=TRUE)),
                  suppressWarnings(ymd_hms(日期, quiet=TRUE))) |> as.Date()
  )
remain <- left_join(com, rem, by = "代码") %>%
  filter(is.na(`纳入/剔除`))
only_in_left <- paste(remain$代码, collapse = ",")
only_in_left

delete <- rem %>% filter(str_detect(`纳入/剔除`, "剔除"))

new <- rem %>% filter(str_detect(`纳入/剔除`, "纳入"))
inter_df <- inner_join(
  delete, new,
  by = "代码",
  suffix = c(".del", ".new")
) %>%
  filter(日期.new < 日期.del)

which(duplicated(inter_df$代码)) ### first round

delete_code <- delete %>%
  anti_join(inter_df, by = "代码") %>%
  mutate(start = as.Date("2017-12-31"))%>%
  select("日期", "代码", "start")

new_code <- new %>%
  anti_join(inter_df, by = "代码") %>%
  mutate(end = as.Date("2025-01-01")) %>%
  select("日期", "代码", "end")

inter_df <- inter_df %>% filter(`代码` != "AJBU.SG",
                                `代码` != "ME8U.SG")
write.csv(inter_df, file = "/Users/yiningbian/Desktop/inter_df.csv")
write.csv(delete_code, file = "/Users/yiningbian/Desktop/delete.csv")
write.csv(new_code, file = "/Users/yiningbian/Desktop/new.csv")



