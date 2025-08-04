## ----setup, include=FALSE-------------------------------------------------------------------------------------------------
knitr::opts_chunk$set(echo = F,eval = T, message = F, warning = F)
rm(list = ls())
library(janitor)
library(tidyverse)
library(gtsummary)
library(gt)
library(caret)
library(pROC)
rm(list = ls())
library(janitor)
library(tidyverse)
library(gtsummary)
library(gt)
library(caret)
library(pROC)
library(stargazer)
library(pander)

# load dat

df_2014 = read_csv("2014_Financial_Data.csv") %>%
  clean_names() %>% rename("ticker" =  "x1") %>%
  mutate(year = 2014) %>%
  rename("price_var_percent" = 'x2015_price_var_percent')
  

df_2015 = read_csv("2015_Financial_Data.csv") %>%
  clean_names() %>% rename("ticker" =  "x1") %>%
  mutate(year = 2015)%>%
  rename("price_var_percent" = 'x2016_price_var_percent')

df_2016 = read_csv("2016_Financial_Data.csv") %>%
  clean_names() %>% rename("ticker" =  "x1") %>%
  mutate(year = 2016)%>%
  rename("price_var_percent" = 'x2017_price_var_percent')

df_2017 = read_csv("2017_Financial_Data.csv") %>%
  clean_names() %>% rename("ticker" =  "x1") %>%
  mutate(year = 2017)%>%
  rename("price_var_percent" = 'x2018_price_var_percent')


df_2018 = read_csv("2018_Financial_Data.csv") %>%
  clean_names() %>% rename("ticker" =  "x1") %>%
  mutate(year = 2018)%>%
  rename("price_var_percent" = 'x2019_price_var_percent')


df = rbind(df_2014, df_2015,df_2016, df_2017, df_2018)




## ----fig.cap= "Stock Performance Prediction Methodology"------------------------------------------------------------------
knitr::include_graphics("md.png")


## ---- fig.cap= "Distribution of Sectors in Our Sample"--------------------------------------------------------------------

# Create a subset with only the relevant features
df_selected <- df %>%
  select(ticker, year, sector, class, revenue, revenue_growth, gross_profit, 
         gross_margin, net_income, return_on_assets, return_on_equity, 
         free_cash_flow, debt_equity_ratio, market_cap, pe_ratio, sector)


# filter incomplete data
selected_companies = df_selected %>%
  group_by(ticker) %>%
  count() %>%
  ungroup() %>%
  filter(n == 5) %>%
  pull(ticker)


df_full_observed = df_selected %>%
  filter(ticker %in% selected_companies)

df_full_observed %>% drop_na %>% group_by(ticker) %>%
  count() %>%
  ungroup() %>%
  filter(n == 5) %>%
  pull(ticker) -> clean_companies

df_clean_companies = df_full_observed %>%
  filter(ticker %in% clean_companies)

df_clean_companies %>%
  group_by(year,sector) %>%
  count() %>%
  arrange(sector) %>%
  filter(year == 2014) %>%
  ungroup() %>%
  select(-year)-> count_by_sector
count_by_sector %>%
  arrange(n) %>%
  ggplot(aes(n, sector %>% reorder(-n), fill = n)) +
  geom_col() + labs(y = 'Sector', x = 'observation number') +
  theme(legend.position = "none")



## ----fig.cap= "Distribution of Performance Level "------------------------------------------------------------------------

# target vraible

df_clean_companies = df_clean_companies %>%
  mutate(price_change =ifelse(class ==1 , 'Increase', 'Decrease') %>% as.factor())



df_clean_companies %>%
  count(price_change) %>%
  mutate(percentage = n / sum(n) * 100) -> change_count 
# change_count

change_count %>%
  ggplot(aes(x = price_change, y = n, fill = price_change)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(round(percentage, 1), "%")), 
            vjust = -0.3, size = 5) +
  labs(x = "Price Change", y = "Count") +
  theme_minimal() +
  theme(legend.position = "none")


## -------------------------------------------------------------------------------------------------------------------------

df_clean_companies %>% select(-c(ticker, year, sector, class)) %>%
tbl_summary(
  by = "price_change",
  statistic = all_continuous() ~ "{mean} ({sd})",
  missing = "no"
) %>%
 add_p() %>%
  bold_labels() %>%
  as_gt() %>%
  gt::tab_options(
    container.width = "100%",
    column_labels.font.size = 8,
    table.font.size = 8,
    data_row.padding = px(2),
    table.width = pct(100)
  ) %>%
  gt::tab_header(
    title = "Table 1: Statistics and Wilcoxon rank sum test"
  )


## ---- fig.cap= "Distribution of Indicators after Preprocessing"-----------------------------------------------------------
cap_value <- function(x) {
  lower <- quantile(x, 0.01)
  upper <- quantile(x, 0.99)
  pmin(pmax(x, lower), upper)
}

df_clean_outliers <- df_clean_companies %>%
  mutate(
    capped_return_on_equity= cap_value(return_on_equity),
    capped_return_on_assets= cap_value(return_on_assets),
    capped_net_income = cap_value(net_income),
    capped_gross_proft= cap_value(gross_profit),
    capped_cash_flow = cap_value(free_cash_flow),
    capped_gross_margin = cap_value(gross_margin),
    capped_debt_equity_ratio = cap_value(debt_equity_ratio)
  ) %>% 
  select(-c(return_on_assets, return_on_equity, net_income, gross_profit, free_cash_flow,
            gross_margin, debt_equity_ratio))%>%
  mutate(log_market_cap = log(market_cap + 1),
         log_revenue = log(revenue + 1),
         log_revenue_growth = log(revenue_growth +2),
  
  
         log_pe_ratio = log(pe_ratio + 1)
         ) %>%
  select(-c(market_cap, revenue,revenue_growth,pe_ratio ))


df_clean_outliers %>% select(-c(ticker, year, sector, class)) %>%
  pivot_longer(-price_change) %>%
  ggplot(aes( price_change, value)) +
  geom_boxplot() +facet_wrap(vars(name), scales = "free")


## ----fig.cap= "Performance by Sector and Year"----------------------------------------------------------------------------
df_clean_outliers %>%
  group_by(year, sector, price_change) %>%
  count() -> sector_years

# sector_years
sector_years %>%
  ggplot(aes(year, n, color= price_change)) +
  geom_path() + facet_wrap(vars(sector), scales = "free")+
  labs(x = "Year", y = "Observation Number") +
  theme_light() +
  theme(legend.position = "bottom")


## ----fig.cap= "Correlation"-----------------------------------------------------------------------------------------------
df_clean_outliers %>% select(-c(ticker, year, sector, price_change)) %>%
  cor() %>% corrplot::corrplot()


## ----results='asis'-------------------------------------------------------------------------------------------------------

# logistic

model_df = df_clean_outliers %>%
  select(-c(ticker, class)) %>%
  mutate(year= as.factor(year))

## train test
set.seed(1)
tr_ids = sample(1: nrow(model_df), floor(nrow(model_df) * 0.75))
tr_df= model_df[tr_ids,]
test_df= model_df[-tr_ids,]

# model
intial_mode = glm(price_change ~ . + year:sector, family = binomial(), data = tr_df)
# summary(intial_mode)

redcuced_model = step(intial_mode, trace = F)
stargazer(intial_mode, redcuced_model, type = "latex", 
          title  = "Logistic Regression", header = F, font.size = "tiny")


## -------------------------------------------------------------------------------------------------------------------------


# Predict the test set probabilities
predicted_prob <- predict(redcuced_model, test_df, type = "response")

# Convert probabilities to binary class predictions
predicted_class <- ifelse(predicted_prob > 0.5, 'Increase', 'Decrease') %>% as.factor()

# Create confusion matrix
conf_matrix <- confusionMatrix(factor(predicted_class), factor(test_df$price_change), positive = "Increase")
conf_matrix$table %>%
  pander(caption = "Confusion Matrix")


## ----fig.cap= "ROC Curve"-------------------------------------------------------------------------------------------------
roc_curve <- roc(test_df$price_change, predicted_prob)
plot(roc_curve, main = "ROC Curve, " %>%
       paste("AUC:", auc(roc_curve) %>% as.numeric() %>% round(3), ""), 
     col = "blue", lwd = 2, cex.main = 0.7,
     cex.lable = 0.7)

