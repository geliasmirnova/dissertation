# install.packages("haven")
# install.packages("fixest")
# install.packages("modelsummary")
# install.packages("rstudioapi")
# install.packages("plm")
# install.packages(c("openxlsx", "dplyr", "purrr", "readxl"))

library(haven)
library(dplyr)
library(plm)
library(stargazer)
library(modelsummary)
library(car)

library(openxlsx)
library(dplyr)
library(purrr)
library(readxl)
# install.packages("data.table")
library(data.table)
# install.packages("readr")
library(readr)
# install.packages("tidyr")
library(tidyr)

# install.packages("naniar")
library(naniar)
# install.packages("MatchIt")
library(MatchIt)
# install.packages("tableone")
# library(tableone)
# install.packages("WeightIt")
# library(WeightIt)
# install.packages("cobalt")
library(cobalt)
# install.packages("rdrobust")
library(rdrobust)
# install.packages("corrplot")
library(corrplot)
# install.packages("sjPlot")
library(sjPlot)
# install.packages("fastDummies")
# library(fastDummies)
library(ggplot2)
# install.packages("lubridate")
library(lubridate)
# install.packages("did")
library(did)


# Данные закупки МЕБЕЛЬ ----------------------------------------------------------

# # Загружаем тестовый файл
# test_file <- "C:/Users/Angelina Smirnova/Desktop/procure/ContractSearch(1-500)_31.10.2025(1).csv"
# 
# test_data <- read.csv(test_file, 
#                       fileEncoding = "Windows-1251",
#                       sep = ";",
#                       stringsAsFactors = FALSE)
# 
# # Убираем кавычки из всех строковых колонок
# test_data_clean <- as.data.frame(lapply(test_data, function(x) {
#   if(is.character(x)) gsub("'", "", x) else x
# }))
# 
# colnames(test_data_clean) <- c(
#   "contract_number_reestr",
#   "buyer", 
#   "buyer_inn",
#   "buyer_kpp",
#   "budget_level",
#   "budget_source",
#   "budget_type",
#   "procurement_type",
#   "number_notice",
#   "supplier_selection_date",
#   "contract_basis_document",
#   "contract_date",
#   "contract_number", 
#   "contract_object",
#   "contract_price",
#   "budget_kod",
#   "kosgy",
#   "kvr",
#   "ikz",
#   "object_name",
#   "object_kod",
#   "object_price",
#   "object_q",
#   "object_total_price", 
#   "supplier_name",
#   "supplier_inn",
#   "supplier_kpp",
#   "last_change_date",
#   "contract_execution_date"
# )
# 
# str(test_data_clean)
# 
# 
# test_data_clean <- test_data_clean %>%
#   mutate(
#     contract_price = as.numeric(gsub("\\s", "", gsub(",", ".", contract_price))),
#     object_price = as.numeric(gsub("\\s", "", object_price)),
#     object_q = as.numeric(object_q),
#     object_total_price = as.numeric(object_total_price),
#     
#     # Даты
#     supplier_selection_date = as.Date(supplier_selection_date, format = "%d.%m.%Y"),
#     contract_date = as.Date(contract_date, format = "%d.%m.%Y"), 
#     contract_execution_date = as.Date(contract_execution_date, format = "%d.%m.%Y"),
#     last_change_date = as.Date(substr(last_change_date, 1, 10), format = "%d.%m.%Y")
#   )
# 
# str(test_data_clean)


folder_path <- "C:/Users/Angelina Smirnova/Desktop/procure"

# Получаем список всех CSV файлов
all_files <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)

# Функция для обработки одного файла
process_file <- function(file_path) {
  data <- read.csv(file_path, 
                   fileEncoding = "Windows-1251",
                   sep = ";",
                   stringsAsFactors = FALSE)
  
  # Убираем кавычки
  data_clean <- as.data.frame(lapply(data, function(x) {
    if(is.character(x)) gsub("'", "", x) else x
  }))
  
  # Переименовываем колонки
  colnames(data_clean) <- c(
    "contract_number_reestr", "buyer", "buyer_inn", "buyer_kpp", "budget_level",
    "budget_source", "budget_type", "procurement_type", "number_notice",
    "supplier_selection_date", "contract_basis_document", "contract_date",
    "contract_number", "contract_object", "contract_price", "budget_kod",
    "kosgy", "kvr", "ikz", "object_name", "object_kod", "object_price",
    "object_q", "object_total_price", "supplier_name", "supplier_inn",
    "supplier_kpp", "last_change_date", "contract_execution_date"
  )
  
  # Преобразуем типы данных
  data_clean <- data_clean %>%
    mutate(
      contract_price = as.numeric(gsub("\\s", "", gsub(",", ".", contract_price))),
      object_price = as.numeric(gsub("\\s", "", object_price)),
      object_q = as.numeric(object_q),
      object_total_price = as.numeric(object_total_price),
      
      supplier_selection_date = as.Date(supplier_selection_date, format = "%d.%m.%Y"),
      contract_date = as.Date(contract_date, format = "%d.%m.%Y"), 
      contract_execution_date = as.Date(contract_execution_date, format = "%d.%m.%Y"),
      last_change_date = as.Date(substr(last_change_date, 1, 10), format = "%d.%m.%Y")
    )
  
  return(data_clean)
}

# Обрабатываем все файлы и объединяем
combined_data <- do.call(rbind, lapply(all_files, process_file))

# Объединяем записи по контрактам
procurement_merged <- combined_data %>%
  group_by(contract_number_reestr) %>%
  summarize(
    buyer = first(buyer),
    buyer_inn = first(buyer_inn),
    buyer_kpp = first(buyer_kpp),
    budget_level = first(budget_level),
    budget_source = first(budget_source),
    budget_type = first(budget_type),
    procurement_type = first(procurement_type),
    number_notice = first(number_notice),
    supplier_selection_date = first(supplier_selection_date),
    contract_basis_document = first(contract_basis_document),
    contract_date = first(contract_date),
    contract_number = first(contract_number),
    contract_object = first(contract_object),
    contract_price = first(contract_price),
    budget_kod = first(budget_kod),
    kosgy = first(kosgy),
    kvr = first(kvr),
    ikz = first(ikz),
    supplier_name = first(supplier_name),
    supplier_inn = first(supplier_inn),
    supplier_kpp = first(supplier_kpp),
    last_change_date = first(last_change_date),
    contract_execution_date = first(contract_execution_date),
    
    object_q = sum(object_q, na.rm = TRUE),
    object_total_price = sum(object_total_price, na.rm = TRUE),
    
    object_price = sum(object_total_price, na.rm = TRUE) / sum(object_q, na.rm = TRUE),
    object_kod = ifelse(n_distinct(object_kod) == 1, first(object_kod), "31"),
    object_name = "мебель"
  ) %>%
  ungroup()

# Получаем список уникальных supplier_inn для выгрузки спарка
unique_suppliers <- procurement_merged %>%
  distinct(supplier_inn) %>%
  filter(!is.na(supplier_inn))

# Сохраняем на компьютер
write.csv(unique_suppliers, "C:/Users/Angelina Smirnova/Desktop/unique_suppliers.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# Очистка данных закупки  --------------------------------------------------
procurement_merged<- procurement_merged %>%
  filter(grepl("^31", object_kod))
# посмотрим какие окпд2 есть
procurement_merged %>% 
  group_by(object_kod) %>%
  summarise(
    n = n()) %>%
  print(n = 1000)

# Компании из Спарка все ------------------------------------------------------
folder_path_comp <- "C:/Users/Angelina Smirnova/Desktop/spark_mebel"

# Функция для преобразования широкого формата в длинный
transform_to_long_format <- function(data) {
  # Идентификатор фирмы
  id_var <- "Код налогоплательщика"
  
  # Определяем переменные с годами и без годов
  all_vars <- names(data)
  year_pattern <- "^202[0-4]"
  dynamic_vars <- all_vars[grepl(year_pattern, all_vars)]
  static_vars <- all_vars[!grepl(year_pattern, all_vars)]
  static_vars <- static_vars[static_vars != ""]
  
  # Сначала преобразуем все динамические переменные в character
  data <- data %>%
    mutate(across(all_of(dynamic_vars), as.character))
  
  # Преобразуем в длинный формат с правильным разделителем
  long_data <- data %>%
    select(all_of(static_vars), all_of(dynamic_vars)) %>%
    pivot_longer(
      cols = all_of(dynamic_vars),
      names_to = "temp",
      values_to = "value"
    ) %>%
    separate(temp, into = c("year", "metric"), sep = ", ", extra = "merge") %>%
    pivot_wider(
      names_from = "metric",
      values_from = "value"
    )
  
  return(long_data)
}


spark_data <-  function(file_path) {
  data <- read_excel(file_path, guess_max = 100000)
  long_data <- transform_to_long_format(data)
  
  # Переименовываем колонки
  colnames(long_data) <- c(
    "N", "company_name", "registration_number", "short_name", "long_name",
    "address", "manager", "manager_post", "manager_inn", "telephone",
    "email", "website", "registration_date", "years_of_life", "liquidation_date",
    "status", "soowners", "inn", "kod_stat", "region", "industry", "org_form",
    "own_form", "gossector_flag", "kod_reason", "previous_inn", "ido",
    "ifr", "ipd", "sro", "procurement_object", "size", "nalog_regime", "year",
    "employers_number",
    "earnings", "costs", "nalog", "fixed_assets",
    "non_current_assets", "net_assets", "current_assets", "assets",
    "longterm_obligations", "shortterm_obligations", "revenue", "sales_cost",
    "gross_profit", "commercial_costs", "administrative_costs", "profit_from_sales",
    "sales_profitability", "ROA"
  )
  
  # Преобразуем типы данных
  long_data <- long_data %>%
    mutate(
      employers_number = as.numeric(employers_number),
      earnings = as.numeric(earnings),
      costs = as.numeric(costs),
      nalog = as.numeric(nalog),
      fixed_assets = as.numeric(fixed_assets),
      non_current_assets = as.numeric(non_current_assets),
      net_assets = as.numeric(net_assets),
      current_assets = as.numeric(current_assets),
      assets = as.numeric(assets),
      longterm_obligations = as.numeric(longterm_obligations),
      shortterm_obligations = as.numeric(shortterm_obligations),
      revenue = as.numeric(revenue),
      sales_cost = as.numeric(sales_cost),
      gross_profit = as.numeric(gross_profit),
      commercial_costs = as.numeric(commercial_costs),
      administrative_costs = as.numeric(administrative_costs),
      profit_from_sales = as.numeric(profit_from_sales),
      sales_profitability = as.numeric(sales_profitability),
      ROA = as.numeric(ROA),
      years_of_life = as.numeric(years_of_life),
      year = as.numeric(year),
      
      registration_date = as.Date(registration_date, format = "%d.%m.%Y"),
      liquidation_date = as.Date(liquidation_date, format = "%d.%m.%Y")
    )
  
  return(long_data)
}


file_torg <-  "C:/Users/Angelina Smirnova/Desktop/spark_mebel/СПАРК_mebel_torg.xlsx"
file_prod <-  "C:/Users/Angelina Smirnova/Desktop/spark_mebel/СПАРК_mebel_prod.xlsx"

data_torg <- spark_data(file_torg)
data_prod <- spark_data(file_prod)

all_company <- rbind(data_torg, data_prod)
datasummary( data_prod$earnings ~   Mean + Median+ SD+ Min + Max, data = data_prod) 
datasummary( data_torg$earnings ~   Mean + Median+ SD+ Min + Max, data = data_torg) 
# str(all_company)

# Компании для гипотезы по закупкам ----
file_procure <-  "C:/Users/Angelina Smirnova/Desktop/spark_mebel/СПАРК_mebel_procure.xlsx"

data_procure <- spark_data(file_procure)

# Подготовка данных к описательным --------------------------------------------
# берем только, компании, которые действовали на 31.12.2024
all_company_2024 <- all_company %>% filter(is.na(liquidation_date) | liquidation_date < as.Date("2024-12-31"))
# фильтруем год
all_company_2024 <- all_company_2024 %>%
  group_by(inn) %>%
  filter(year == max(year)) %>%  # берем максимальный год (2024)
  slice(1) %>%  # на случай дубликатов берем первую запись
  ungroup()

# Объединяем данные по ИНН поставщика
procurement_company <- procurement_merged %>%
  left_join(all_company_2024, by = c("supplier_inn" = "inn"))

# Создаем переменную is_small
procurement_company <- procurement_company %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0)))

gg_miss_var(procurement_company)

#  Описательные статистики компаний отралси, выигрывавшие закупки, не только СМП -------------------------------------------------
str(procurement_company)
for_statistics <- dplyr::select(procurement_company, 
                                c('object_q',
                                  'contract_price',
                                  'years_of_life', 
                                  'employers_number',
                                  'revenue', 'fixed_assets', 'profit_from_sales',
                                  'is_small'
                                ))

for_statistics <- na.omit(for_statistics)

for_statistics_cor <-  for_statistics
corrplot(cor(for_statistics_cor))

# Корреляционная матрица
tab_corr(for_statistics_cor, wrap.labels = 10,
         CSS = list(
           css.thead = " font-style:italic; font-weight:normal; border-top:double black;
border-bottom:1px solid black; padding:0.2cm; ",
           css.firsttablecol = "font-style:italic; text-align:center; padding:0.1cm; "))

# Табличка описательных статистик
datasummary( All(for_statistics_cor) ~   Mean + Median+ SD+ Min + Max, data = for_statistics) 

# --- то же самое для компаний, не выигравших закупку ---- 
# Объединяем данные по ИНН поставщика
all_company_no_procurement <- all_company_2024 %>%
  anti_join(procurement_merged, by = c("inn" = "supplier_inn"))

# Создаем переменную is_small
all_company_no_procurement <- all_company_no_procurement %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0)))

for_statistics_no_proc <- dplyr::select(all_company_no_procurement, 
                                        c(
                                          'years_of_life', 'employers_number',
                                          'revenue', 'fixed_assets','profit_from_sales',
                                          # 'ROA',
                                          'is_small'))

for_statistics_no_proc <- na.omit(for_statistics_no_proc)

corrplot(cor(for_statistics_no_proc))

# Корреляционная матрица с настройками:
tab_corr(for_statistics_no_proc, wrap.labels = 10,
         CSS = list(
           css.thead = " font-style:italic; font-weight:normal; border-top:double black;
border-bottom:1px solid black; padding:0.2cm; ",
           css.firsttablecol = "font-style:italic; text-align:center; padding:0.1cm; "))

#табличка описательных статистик
datasummary( All(for_statistics_no_proc) ~   Mean + Median+ SD+ Min + Max, data = for_statistics_no_proc) 

# Графики по закупкам -----------------------------------------------------------------
str(procurement_company)
# сейчас year - это 2024, если есть данные по компании победителю в спарк и НА, если нет, 
# берем данные по компаниям, ктоорые выигрывали закупки (не только мебельные)
data_proc_2024 <- data_procure %>%
  filter(year == 2024) 

# Объединяем данные по ИНН поставщика
procurement_company_h1 <- procurement_merged %>%
  left_join(data_proc_2024, by = c("supplier_inn" = "inn")) %>%
  mutate(year = year(contract_date))%>%
  filter(year %in% 2020:2023)

# Создаем переменную is_small
procurement_company_h1 <- procurement_company_h1 %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0)))

# заменяем на год закупки
for_graph <- procurement_company_h1 %>%
  select(object_q, contract_price, is_small, year) %>%
  na.omit()

# Суммарный объем закупок мебели у малого бизнеса за 2020-2023
plot1 <- for_graph %>%
  filter(is_small == 1) %>%
  group_by(year) %>%
  summarise(total_volume = sum(contract_price, na.rm = TRUE)) %>%
  ggplot(aes(x = factor(year), y = total_volume)) +
  geom_col(fill = "steelblue") +
  labs(title = "Суммарный объем закупок мебели у малого бизнеса",
       x = "Год", y = "Объем закупок, руб") +
  theme_minimal() +
  scale_y_continuous(labels = scales::comma)  

print(plot1)

# Суммарный объем закупок мебели у всего бизнеса за 2020-2023
plot2 <- for_graph %>%
  group_by(year) %>%
  summarise(total_volume = sum(contract_price, na.rm = TRUE)) %>%
  ggplot(aes(x = factor(year), y = total_volume)) +
  geom_col(fill = "darkblue") +
  labs(title = "Суммарный объем закупок мебели у всего бизнеса",
       x = "Год", y = "Объем закупок, руб") +
  theme_minimal() + scale_y_continuous(labels = scales::comma) 
print(plot2) 

# Суммарный объем закупок мебели у крупного и среднего бизнеса за 2020-2023
plot3 <- for_graph %>%
  filter(is_small == 0) %>%
  group_by(year) %>%
  summarise(total_volume = sum(contract_price, na.rm = TRUE)) %>%
  ggplot(aes(x = factor(year), y = total_volume)) +
  geom_col(fill = "darkblue") +
  labs(title = "Суммарный объем закупок мебели у среднего и крупного бизнеса",
       x = "Год", y = "Объем закупок, руб") +
  theme_minimal() +
  scale_y_continuous(labels = scales::comma)  
print(plot3)

# Количество победителей закупок в разрезе размера компаний по годам
plot4 <- for_graph %>%
  mutate(company_size = ifelse(is_small == 1, "Малые", "Средние и Крупные")) %>%
  count(year, company_size) %>%
  ggplot(aes(x = factor(year), y = n, fill = company_size)) +
  geom_col(position = "dodge") + 
  scale_fill_manual(values = c("Средние и Крупные" = "darkblue", "Малые" = "steelblue")) +
  labs(title = "Количество побед в закупках мебели по размеру компаний",
       x = "Год", y = "Количество побед", fill = "Размер компании") +
  theme_minimal()
print(plot4)

# Объем закупок в разрезе размера компаний по годам
plot5 <- for_graph %>%
  mutate(company_size = ifelse(is_small == 1, "Малые", "Средние и Крупные")) %>%
  group_by(year, company_size) %>%
  summarise(total_volume = sum(contract_price, na.rm = TRUE)) %>%
  ggplot(aes(x = factor(year), y = total_volume, fill = company_size)) +
  geom_col(position = "dodge") + 
  scale_fill_manual(values = c("Средние и Крупные" = "darkblue", "Малые" = "steelblue")) +
  labs(title = "Объем закупок мебели по размеру компаний",
       x = "Год", y = "Объем закупок", fill = "Размер компании") +
  theme_minimal() +
  scale_y_continuous(labels = scales::comma)
print(plot5)

# график распределения закупок по году на примере 2023 года

plot6 <- procurement_merged %>%
  filter(year(contract_date) == 2023) %>%
  count(contract_date) %>%
  ggplot(aes(x = contract_date, y = n)) +
  geom_col(fill = "darkblue") +
  scale_x_date(date_breaks = "1 month", date_labels = "%b %Y") +
  labs(title = "Распределение закупок по дням в 2023 году",
       x = "Месяц", y = "Количество закупок") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_y_continuous(labels = scales::comma)
print(plot6)

# Ящики с усами по переменным и выбросы ----------
p1 <- ggplot(for_graph, aes(x = "", y = contract_price)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Цена контракта", y = "Цена (руб)", x = "") +
  theme_minimal()

print(p1)

boxplot(for_graph$contract_price,
        main = "Распределение цены контракта",
        ylab = "Цена контракта",
        xlab = "",
        col = "steelblue",
        border = "darkblue")

# Ящик с усами для object_q  
p2 <- ggplot(for_graph, aes(x = "", y = object_q)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Количество объектов", y = "Количество", x = "") +
  theme_minimal()
print(p2)

# for_graph - датасет только по закупкам, создаем for_graph_comp - только по компаниям
for_graph_comp <- all_company %>%
  select(employers_number,
         revenue, fixed_assets,profit_from_sales, year) %>% na.omit()

ggplot(for_graph_comp, aes(x = "", y = revenue)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Выручка", y = "Количество", x = "") +
  theme_minimal()

ggplot(for_graph_comp, aes(x = "", y = fixed_assets)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Основные средства", y = "Количество", x = "") +
  theme_minimal()

ggplot(for_graph_comp, aes(x = "", y = profit_from_sales)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Прибыль от продаж", y = "Количество", x = "") +
  theme_minimal()

ggplot(for_graph_comp, aes(x = "", y = employers_number)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Количество сотрудников", y = "Количество", x = "") +
  theme_minimal()

# Данные для Гипотезы 2: есть ли эффект на вероятность победы в закупке? -------------
# собираем датасет
# год не имеет значения, по всем компаниям есть 5 лет 
# берем данные по компаниям, которые выигрывали закупки (не только мебельные)
data_proc_2024 <- data_procure %>%
  filter(year == 2024) 

# Объединяем данные по ИНН поставщика
procurement_company_h1 <- procurement_merged %>%
  left_join(data_proc_2024, by = c("supplier_inn" = "inn")) %>%
  mutate(year = year(contract_date))%>%
  filter(year %in% 2020:2023)

# Создаем переменную is_small
procurement_company_h1 <- procurement_company_h1 %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0)))

# Создаем переменные для логита и разрывной регрессии
procurement_company_rdd <- procurement_company_h1 %>%
  mutate(
    time_from_reform = as.numeric(contract_date - as.Date("2022-01-01")),
    post_2022 = ifelse(time_from_reform >= 0, 1, ifelse(is.na(contract_date), NA, 0)),
    contract_price_log = log(contract_price + 1),
    procurement_type_f = as.factor(procurement_type),
    region_f = as.factor(region))

sum(is.na(procurement_company_h1$is_small))
# пропусков 42111 до и 26550 после выгрузки спарка по списку инн из контрактов

# Функция для удаления выбросов по IQR
remove_outliers_iqr <- function(data, column, multiplier = 1.5) {
  q <- quantile(data[[column]], c(0.25, 0.75), na.rm = TRUE)
  iqr <- q[2] - q[1]
  lower <- q[1] - multiplier * iqr
  upper <- q[2] + multiplier * iqr
  
  data[data[[column]] >= lower & data[[column]] <= upper, ]
}

# Применяем очистку последовательно
procurement_clean <- procurement_company_rdd

# Очистка по contract_price_log
procurement_clean <- remove_outliers_iqr(procurement_clean, "contract_price_log")

# Очистка по object_q - не нужна

procurement_company_rdd <- procurement_clean 

# Сам логит  ---------------------------------------------------------------

# str(procurement_company_rdd)
# не добавляю фиксированные эффекты года из-за мультиколл с пост_2022

logit_model_contract <- glm(is_small ~ post_2022 + object_q + contract_price_log + 
                              procurement_type_f,
                            family = binomial(link = "logit"),
                            data = procurement_company_rdd)
summary(logit_model_contract)
# Красивый вывод логит модели
stargazer(logit_model_contract, 
          type = "html",
          title = "Логит модель: Вероятность победы малого предприятия",
          dep.var.labels = "Победа малого предприятия (is_small = 1)",
          covariate.labels = c("После 2022 года", 
                               "Количество объектов в закупке",
                               "Лог цены контракта"),
          omit = c("procurement_type_f"),
          omit.labels = c("Способ определения поставщика (дамми)"),
          notes = "Контроль: тип закупки")

# Разрывная регрессия ----
# используем её, так как из-за мильтуколлинеарности с пост_2022 не можем добавить дамми года, 
# которые должны включат в себя другие изменения в экономике, 
# которые могли повлиять на вероятность победы МБ

str(procurement_company_rdd)
# Автоматический выбор ширины окна
bw_selector <- rdbwselect(y = procurement_company_rdd$is_small,
                          x = procurement_company_rdd$time_from_reform,
                          c = 0)
print(bw_selector)
summary(bw_selector)
bw_selector$bws[1]
# Разрывная регрессия с оптимальным окном и контролями
# не беру регион, потому что это регион компании, а не закупки + по нему НА)
rd_model1 <- rdrobust(y = procurement_company_rdd$is_small,
                      x = procurement_company_rdd$time_from_reform,
                      c = 0,
                      covs = cbind(procurement_company_rdd$object_q,
                                   procurement_company_rdd$contract_price_log,
                                   # as.numeric(procurement_company_rdd$region_f),
                                   as.numeric(procurement_company_rdd$procurement_type_f)
                      ),
                      h = bw_selector$bws[1])  # используем оптимальную ширину

summary(rd_model1)


rdplot(y = procurement_company_rdd$is_small,
       x = procurement_company_rdd$time_from_reform,
       c = 0,
       title = "Эффект реформы на вероятность закупок у малого бизнеса",
       x.label = "Время от повышения нормы закупок у СМП (дни)",
       y.label = "Вероятность закупок у СМП",
       col.dots = "steelblue",
       col.lines = "darkred")

# Разрывная регрессия с окном ±1 год
rd_model_1year <- rdrobust(y = procurement_company_rdd$is_small,
                           x = procurement_company_rdd$time_from_reform,
                           c = 0,
                           covs = cbind(procurement_company_rdd$object_q,
                                        procurement_company_rdd$contract_price_log,
                                        # as.numeric(procurement_company_rdd$region_f),
                                        as.numeric(procurement_company_rdd$procurement_type_f)),
                           h = 365) 

summary(rd_model_1year)

# проверка робастности
# Половина оптимального окна 
rdd_half <- rdrobust(y = procurement_company_rdd$is_small,
                     x = procurement_company_rdd$time_from_reform,
                     c = 0,
                     covs = cbind(procurement_company_rdd$object_q,
                                  procurement_company_rdd$contract_price_log,
                                  # as.numeric(procurement_company_rdd$region_f),
                                  as.numeric(procurement_company_rdd$procurement_type_f)),
                     h = (bw_selector$bws[1] * 0.5))
summary(rdd_half)

# Двойное окно 
rdd_double <- rdrobust(y = procurement_company_rdd$is_small,
                       x = procurement_company_rdd$time_from_reform,
                       c = 0,
                       h = bw_selector$bws[1] * 2)
summary(rdd_double)

# Дополнительно: проверка с разными ядрами
rd_model_uniform <- rdrobust(y = procurement_company_rdd$is_small,
                             x = procurement_company_rdd$time_from_reform,
                             c = 0,
                             covs = cbind(procurement_company_rdd$object_q,
                                          procurement_company_rdd$contract_price_log,
                                          # as.numeric(procurement_company_rdd$region_f),
                                          as.numeric(procurement_company_rdd$procurement_type_f)),
                             h = bw_selector$bws[1],
                             kernel = "uniform")

rd_model_epanechnikov <- rdrobust(y = procurement_company_rdd$is_small,
                                  x = procurement_company_rdd$time_from_reform, 
                                  c = 0,
                                  h = bw_selector$bws[1],
                                  kernel = "epanechnikov")


# вывод для 5 вариантов RDD

# Список моделей
models <- list(
  "Оптимальное окно" = rd_model1,
  "Половина оптимального окна" = rdd_half,
  "Удвоенное оптимальное окно" = rdd_double,
  # "Окно ±1 год" = rd_model_1year,
  "Равномерное ядро" = rd_model_uniform,
  "Ядро Епанечникова" = rd_model_epanechnikov
)

# Вывод результатов в таблицу
results <- data.frame(
  Модель = names(models),
  Эффект = sapply(models, function(m) round(m$coef[1], 4)),
  P_значение = sapply(models, function(m) round(m$pv[1], 4)),
  Наблюдения = sapply(models, function(m) paste0(m$N_h[1], "/", m$N_h[2]))
)

# Добавляем звездочки значимости
results$Значимость <- sapply(results$P_значение, function(p) {
  ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.1, "*", "")))
})

print(results)

# Плацебо
rd_model_pl180 <- rdrobust(y = procurement_company_rdd$is_small,
                           x = procurement_company_rdd$time_from_reform,
                           c = 180,
                           covs = cbind(procurement_company_rdd$object_q,
                                        procurement_company_rdd$contract_price_log,
                                        # as.numeric(procurement_company_rdd$region_f),
                                        as.numeric(procurement_company_rdd$procurement_type_f)
                           ),
                           h = bw_selector$bws[1]) 

rd_model_pl_180 <- rdrobust(y = procurement_company_rdd$is_small,
                            x = procurement_company_rdd$time_from_reform,
                            c = -180,
                            covs = cbind(procurement_company_rdd$object_q,
                                         procurement_company_rdd$contract_price_log,
                                         # as.numeric(procurement_company_rdd$region_f),
                                         as.numeric(procurement_company_rdd$procurement_type_f)
                            ),
                            h = bw_selector$bws[1]) 

rd_model_pl90 <- rdrobust(y = procurement_company_rdd$is_small,
                          x = procurement_company_rdd$time_from_reform,
                          c = 90,
                          covs = cbind(procurement_company_rdd$object_q,
                                       procurement_company_rdd$contract_price_log,
                                       # as.numeric(procurement_company_rdd$region_f),
                                       as.numeric(procurement_company_rdd$procurement_type_f)
                          ),
                          h = bw_selector$bws[1]) 

rd_model_pl_90 <- rdrobust(y = procurement_company_rdd$is_small,
                           x = procurement_company_rdd$time_from_reform,
                           c = -90,
                           covs = cbind(procurement_company_rdd$object_q,
                                        procurement_company_rdd$contract_price_log,
                                        # as.numeric(procurement_company_rdd$region_f),
                                        as.numeric(procurement_company_rdd$procurement_type_f)
                           ),
                           h = bw_selector$bws[1])

models_pl <- list(
  "+ 180" = rd_model_pl180,
  "- 180" = rd_model_pl_180,
  "+ 90" = rd_model_pl90,
  "- 90" = rd_model_pl_90
)

# Вывод результатов в таблицу
results_pl <- data.frame(
  Модель = names(models_pl),
  Эффект = sapply(models_pl, function(m) round(m$coef[1], 4)),
  P_значение = sapply(models_pl, function(m) round(m$pv[1], 4)),
  Наблюдения = sapply(models_pl, function(m) paste0(m$N_h[1], "/", m$N_h[2]))
)

# Добавляем звездочки значимости
results_pl$Значимость <- sapply(results_pl$P_значение, function(p) {
  ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.1, "*", "")))
})

print(results_pl)

# Данные Гипотеза 1: есть ли эффект от закупок на финансовые показатели к --------

# данные по контрактам: procurement_merged
# данные по компаниям по годам: all_company

# Создаем датасет с фактами побед в госзакупках
procurement_wins <- procurement_merged %>%
  mutate(year_of_win = year(contract_date)) %>%
  filter(year_of_win %in% 2020:2023) %>%
  group_by(supplier_inn, year_of_win) %>%
  summarise(
    win_count = n(),  # количество побед в году
    total_contract_amount = sum(contract_price, na.rm = TRUE)  # общая сумма контрактов
  ) %>%
  ungroup() %>%
  mutate(has_win = 1)  # факт победы = 1


# описательные статистики:
datasummary( All(procurement_wins)  ~   Mean + Median+ SD+ Min + Max, data = procurement_wins) 

# теперь только с первым годом победы
procurement_wins <- procurement_merged %>%
  mutate(year_of_win = year(contract_date)) %>%
  filter(year_of_win %in% 2020:2023) %>%
  group_by(supplier_inn) %>%
  summarise(
    first_year_of_win = min(year_of_win, na.rm = TRUE),   # первый год победы
    win_count = n(),                                # общее количество побед за все годы
    total_contract_amount = sum(contract_price, na.rm = TRUE),  # общая сумма контрактов
    .groups = "drop"
  ) %>%
  mutate(has_win = 1)   # индикатор наличия побед
# str(all_company)
# str(procurement_wins)
sum(is.na(procurement_wins$supplier_inn))

all_company$year <- as.numeric(all_company$year)

class(all_company$inn)
class(procurement_wins$supplier_inn)

# Присоединяем к all_company
all_company_with_wins <- all_company %>%
  left_join(procurement_wins, by = c("inn" = "supplier_inn")) %>%
  # заменяем NA на 0 где нет побед
  mutate(
    has_win = ifelse(is.na(has_win), 0, has_win),
    win_count = ifelse(is.na(win_count), 0, win_count),
    total_contract_amount = ifelse(is.na(total_contract_amount), 0, total_contract_amount)
  ) 

sum(is.na(all_company$inn))
sum(is.na(all_company_with_wins$inn))

str(all_company_with_wins)
mean(all_company_with_wins$has_win)

# компаний выигрывали в закупках или 974 мебельных компаний по 4880 закупкам
all_company_with_wins %>%
  filter(has_win == 1) %>%
  # distinct(inn) %>%
  nrow()


# статистики:
all_company_with_wins %>%
  group_by(industry) %>%
  summarise(
    n = n(),
    per_cent_of_winners = mean(has_win, na.rm = TRUE)*100,
    total_winners = sum(has_win, na.rm = TRUE),
    win_count = sum(win_count, na.rm = TRUE),
    mean_total_contract_amount = sum(total_contract_amount)
  )


all_company_with_wins <- all_company_with_wins %>%
  mutate(
    log_revenue = ifelse(revenue >=0, log(revenue + 1), NA),  # логарифм выручки
    log_employers = ifelse(employers_number >=0, log(employers_number + 1), NA), # логарифм количества сотрудников  
    log_fixed_assets = ifelse(fixed_assets >= 0, log(fixed_assets+1), NA)  # логарифм основных средств
  )


# Создаем Тритмент - 2022 год для Гипотезы 3 -----------------------------------------------------
all_company_with_wins <- all_company_with_wins %>%
  mutate(
    treatment = ifelse(has_win == 1, 1, 0),
    post = ifelse(year >= 2022, 1, 0),
    did = treatment * post
  ) %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0))) %>% 
  filter(is_small == 1)



# Гипотеза 3: влияние реформы на компанию - заведомо ноль шансов на значимость --------
# all_company_with_wins - датасет где есть факт победы/нет компании в закупке, но без фильтра по году выигрыша (т.е. 2020 не убрала)

gg_miss_var(all_company_with_wins)

# очистка от выбросов
all_company_with_wins_clean <-  all_company_with_wins
all_company_with_wins_clean <- remove_outliers_iqr(all_company_with_wins_clean, "log_revenue", multiplier = 1.5)
all_company_with_wins_clean <- remove_outliers_iqr(all_company_with_wins_clean, "log_fixed_assets", multiplier = 1.5)
all_company_with_wins_clean <- remove_outliers_iqr(all_company_with_wins_clean, "profit_from_sales", multiplier = 5)

all_company_with_wins_clean <- all_company_with_wins_clean %>%
  filter(!is.na(treatment))

# параллельность претрендов

# Проверка параллельных претрендов ДО 2022
pre_trend_data_2022 <- all_company_with_wins_clean %>%
  filter(year < 2022)  %>% # только годы до реформы
  select(year, log_revenue, treatment, profit_from_sales, log_fixed_assets)
# 7575 наблюдений

# есть данные по 2020 и по 2021, их не равное кол-во (не по 29 253, а 3749 и 3826, 
# т.к. при очистке от выбросов также очистились НА)
table(pre_trend_data_2022$year)

# Претренды для выручки
pre_revenue_2022 <- lm(log_revenue ~ factor(year) * treatment, data = pre_trend_data_2022)
summary(pre_revenue_2022)

# Претренды для прибыли
pre_profit_2022 <- lm(profit_from_sales ~ factor(year) * treatment, data = pre_trend_data_2022)
summary(pre_profit_2022)

# Претренды для основных средств
pre_assets_2022 <- lm(log_fixed_assets ~ factor(year) * treatment, data = pre_trend_data_2022)
summary(pre_assets_2022)

# factor(year)2021:treatment незначим во всех моделях

pretrend_models <- list(pre_revenue_2022, pre_profit_2022, pre_assets_2022)
stargazer(pretrend_models, 
          type = "html",
          title = "Параллельность трендов до 2022 года",
          dep.var.labels = c("Log (Выручка)", "Прибыль", 
                             "Log (Основные средства)"),
          single.row = FALSE,
          no.space = TRUE,
          digits = 3)

# Претренды параллельны (везде принимается Н0)
pre_results <- data.frame(
  Переменная = c("Выручка", "Прибыль", "Основные средства"),
  P_Value_2021 = c(
    summary(pre_revenue_2022)$coefficients["factor(year)2021:treatment", 4],
    summary(pre_profit_2022)$coefficients["factor(year)2021:treatment", 4],
    summary(pre_assets_2022)$coefficients["factor(year)2021:treatment", 4]
  ))


print(pre_results)


# графики
# График 1: log_revenue
ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(log_revenue, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  labs(title = "Динамика log(Выручка)", x = "Год", y = "log(Выручка)", color = "Группа") +
  theme_minimal()
# с трендами
ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(log_revenue, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  # Добавляем линии тренда до и после 2022 года с доверительными интервалами
  geom_smooth(data = . %>% filter(year <= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  geom_smooth(data = . %>% filter(year >= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  labs(title = "Динамика log(Выручка)", x = "Год", y = "log(Выручка)", color = "Группа") +
  theme_minimal()

# График 2: profit_from_sales
ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(profit_from_sales, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  labs(title = "Динамика прибыли", x = "Год", y = "Прибыль", color = "Группа") +
  theme_minimal()

ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(profit_from_sales, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  # Добавляем линии тренда до и после 2022 года с доверительными интервалами
  geom_smooth(data = . %>% filter(year <= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  geom_smooth(data = . %>% filter(year >= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  labs(title = "Динамика прибыли", x = "Год", y = "Прибыль", color = "Группа") +
  scale_y_continuous(labels = scales::comma) +
  theme_minimal()

# График 3: log_fixed_assets
ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(log_fixed_assets, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  labs(title = "Динамика log(Основные средства)", x = "Год", y = "log(Основные средства)", color = "Группа") +
  theme_minimal()

ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(log_fixed_assets, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  # Добавляем линии тренда до и после 2022 года с доверительными интервалами
  geom_smooth(data = . %>% filter(year <= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  geom_smooth(data = . %>% filter(year >= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  labs(title = "Динамика log(Основные средства)", x = "Год", y = "log(Основные средства)", color = "Группа") +
  theme_minimal()

# сама проверка Гипотезы 3 ----
did_models3 <- list()

# 1. DiD для лог выручки
did_models3$revenue <- lm(log_revenue ~ did + post + treatment 
                          + log_employers + log_fixed_assets + profit_from_sales + years_of_life
                          + industry + region,
                          data = all_company_with_wins_clean)

# 3. DiD для прибыли от продаж
did_models3$profit <- lm(profit_from_sales ~ did + post + treatment 
                         + log_revenue + log_employers + log_fixed_assets + years_of_life
                         + industry + region,
                         data = all_company_with_wins_clean)

# 4. DiD для лог основных средств
did_models3$assets <- lm(log_fixed_assets ~ did + post + treatment 
                         + log_revenue + log_employers + profit_from_sales + years_of_life
                         + industry + region,
                         data = all_company_with_wins_clean)
vif(did_models3$revenue)
vif(did_models3$profit)
vif(did_models3$assets)
# мультиколлинеарности нет

modelsummary(did_models3, 
             title = "DiD Models",
             output =  "html",
             stars = TRUE,
             coef_omit = "^(industry|region)")

stargazer(did_models3, 
          type = "html",
          title = "Разность разностей: влияние реформы 2022 года",
          dep.var.labels = c("Log (Выручка)", "Прибыль", 
                             "Log (Основные средства)"),
          omit = c("region", "industry"),
          omit.labels = c("Регион (фикс. эффекты)", "Отрасль (фикс. эффекты)"),
          covariate.labels = c("После 2022 * Treatment",   # did
                               "После 2022",                       # post
                               "Treatment",                        # treatment
                               "Возраст компании",
                               "Log (Количество сотрудников)",    # log_employers
                               "Log (Выручка)",                    # log_revenue
                               "Прибыль",                          # profit_from_sales
                               "Log (Основные средства)"),         # log_fixed_assets
          order = c("did", "post", "treatment", "years_of_life","log_employers","log_revenue", 
                    "profit_from_sales", "log_fixed_assets"),
          single.row = FALSE,
          no.space = TRUE,
          digits = 3)

# Создаем Тритмент - выигрыш в закупке --------------------------------------------

all_company_with_wins_2 <- all_company_with_wins %>%
  mutate(
    treatment = ifelse(!is.na(first_year_of_win), 1, 0),
    post = ifelse(year >= first_year_of_win & !is.na(first_year_of_win), 1, 0),
    did = treatment * post)

# Проверяем
all_company_with_wins_2 %>%
  group_by(first_year_of_win) %>%
  summarise(n_companies = n_distinct(inn))


# убираем компании, где первый выигрыш в 2020, т.к.к для них нет периода до
all_company_with_wins_filtered <- all_company_with_wins_2 %>%
  filter(is.na(first_year_of_win) | first_year_of_win != 2020)

# Гипотеза 1 ступенчатый диф-диф и условная параллельность претрендов ---------------------------

# Проверка: после оценки модели смотрим summary
summary(att_gt_results)
gg_miss_var(all_company_with_wins_2)

all_company_with_wins_filtered <- all_company_with_wins_2 %>%
  filter(is.na(first_year_of_win) | first_year_of_win != 2020) %>%
  mutate(
    inn = as.numeric(inn),
    first_year_of_win = ifelse(is.na(first_year_of_win), 0, first_year_of_win)) %>%
  select (treatment, post, did, inn, first_year_of_win, year, log_revenue, log_employers, 
          log_fixed_assets, 
          profit_from_sales, industry, region, years_of_life) %>% 
  na.omit()

all_company_with_wins_filtered %>%
  group_by(first_year_of_win) %>%
  summarise(n_companies = n_distinct(inn))

check <-  all_company_with_wins_filtered %>%
  filter(first_year_of_win > 0) %>% 
  group_by(inn) %>%
  summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    first_year_of_win,
    years_before_treatment = first_year_of_win - min_year,
    has_pre_period = years_before_treatment > 0
  ) %>%
  ungroup()

# где-то у четверти нет предпериода, из-за удаления НА

# удаляем компании, для которых нет предпериода
companies_to_remove <- all_company_with_wins_filtered %>%
  filter(first_year_of_win > 0) %>%
  group_by(inn) %>%
  summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE), 
    years_before_treatment = first_year_of_win - min_year,
  ) %>%
  ungroup() %>%
  filter(years_before_treatment <= 0) %>%
  pull(inn)

all_company_with_wins_filtered <- all_company_with_wins_filtered %>%
  filter(!inn %in% companies_to_remove)

# достаточно ли наблюдений в каждой группе?
treatment_check <- all_company_with_wins_filtered %>%
  group_by(first_year_of_win, year) %>%
  summarise(
    n_treated = sum(treatment == 1, na.rm = TRUE),
    n_control = sum(treatment == 0, na.rm = TRUE),
    .groups = "drop"
  ) 

print(treatment_check, n = Inf)  

all_company_with_wins_filtered %>%
  group_by(first_year_of_win) %>%
  summarise(n_companies = n_distinct(inn))

# считаем саму оценку 
att_results_revenue <- att_gt(
  yname = "log_revenue",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = all_company_with_wins_filtered,
  xformla = ~ log_employers  + years_of_life, 
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE 
)

summary(att_results_revenue)
# P-value for pre-test of parallel trends assumption:  0.91599 - параллельно

att_results_profit <- att_gt(
  yname = "profit_from_sales",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = all_company_with_wins_filtered,
  xformla = ~ log_employers  + years_of_life,
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE
)

summary(att_results_profit)

att_results_assets <- att_gt(
  yname = "log_fixed_assets",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = all_company_with_wins_filtered,
  xformla = ~ log_employers + years_of_life,
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE
)

summary(att_results_assets)


# Мэтчинг Гипотеза 1  -------------------------------------------------------

# берем для каждой компании самый ранний год появления
matching_data_pre <- all_company_with_wins_filtered %>%
  group_by(inn) %>%
  # filter(year == min_year)  %>%
  # Находим самый ранний год для каждой компании
  mutate(min_year = min(year)) %>%
  # Берем данные только за самый ранний год
  filter(year == min_year) %>%
  ungroup() %>%
  select(treatment, inn, log_revenue, log_employers, 
         log_fixed_assets,
         profit_from_sales, industry, region, years_of_life, min_year)

table(matching_data_pre$min_year)

# PSM мэтчинг
matched_result <- matchit(
  treatment ~ log_revenue + log_employers + 
    log_fixed_assets +
    profit_from_sales + industry + region + years_of_life,
  data = matching_data_pre,
  method = "nearest",    
  distance = "glm",      
  ratio = 1,             
  replace = FALSE)

summary(matched_result)

# Получаем мэтченные компании
matched_companies <- match.data(matched_result)$inn
matching_data_pre_after <- matching_data_pre %>%
  filter(inn %in% matched_companies) %>%
  group_by(inn) %>%
  ungroup()

# Создаем полную панель мэтченных компаний для staggered DiD
matched_panel_data <- all_company_with_wins_filtered %>%
  filter(inn %in% matched_companies) %>%
  group_by(inn) %>%
  ungroup()

# Проверяем результаты
summary(matched_result)
table(matched_panel_data$treatment)


# Выводим красивую таблицу результатов мэтчинга
tab <- CreateTableOne(vars = c("log_revenue", "log_employers", 
                               "log_fixed_assets",
                               "profit_from_sales",  "years_of_life"),
                      strata = "treatment", 
                      data = matching_data_pre,
                      factorVars = c("industry", "region"),
                      test = TRUE)
tab
print(tab, smd = TRUE)

tab_after <- CreateTableOne(vars = c("log_revenue", "log_employers", 
                                     "log_fixed_assets",
                                     "profit_from_sales",  "years_of_life"),
                            strata = "treatment", 
                            data = matching_data_pre_after,
                            factorVars = c("industry", "region"),
                            test = TRUE)
tab_after

# straggered DiD на мэтченных данных ----------------------------------------------------------

matched_panel_data <- matched_panel_data %>%
  mutate(inn = as.numeric(factor(inn)))


# достаточно ли наблюдений в каждой группе?
treatment_check <- matched_panel_data %>%
  group_by(first_year_of_win, year) %>%
  summarise(
    n_treated = sum(treatment == 1, na.rm = TRUE),
    n_control = sum(treatment == 0, na.rm = TRUE),
    .groups = "drop"
  ) 

matched_panel_data %>%
  group_by(first_year_of_win) %>%
  summarise(n_companies = n_distinct(inn))

# считаем саму оценку  
att_results_revenue <- att_gt(
  yname = "log_revenue",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = matched_panel_data,
  xformla = ~ log_employers  + years_of_life, 
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE 
)

summary(att_results_revenue)

att_results_profit <- att_gt(
  yname = "profit_from_sales",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = matched_panel_data,
  xformla = ~ log_employers  + years_of_life,
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE 
)

summary(att_results_profit)

att_results_assets <- att_gt(
  yname = "log_fixed_assets",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = matched_panel_data,
  xformla = ~ log_employers + years_of_life,
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE 
)

summary(att_results_assets)


# Результаты в динамике
dynamic_effects_revenue <- aggte(att_results_revenue, type = "dynamic")
dynamic_effects_profit <- aggte(att_results_profit, type = "dynamic")
dynamic_effects_assets <- aggte(att_results_assets, type = "dynamic")


models_did <- list(
  "Log(Выручка)" = dynamic_effects_revenue ,
  "Прибыль" = dynamic_effects_profit,
  "Log(Основные средства)" = dynamic_effects_assets)

# Красивый вывод через modelsummary
modelsummary(
  models_did,
  stars = TRUE,  # Включаем звездочки
  title = "Ступенчатая разность разностей: влияние выигрыша контракта в динамике",
  gof_omit = "Std.Errors|by|ngroup|ntime|type"
)


# Результаты по группам

# Агрегируем результаты
overall_revenue <- aggte(att_results_revenue, type = "group")
overall_profit <- aggte(att_results_profit, type = "group") 
overall_assets <- aggte(att_results_assets, type = "group")


models_did2 <- list(
  "Log(Выручка)" = overall_revenue,
  "Прибыль" = overall_profit,
  "Log(Основные средства)" = overall_assets)

# Красивый вывод через modelsummary
modelsummary(
  models_did2,
  stars = TRUE,  # Включаем звездочки
  title = "Ступенчатая разность разностей: влияние выигрыша контракта по группам",
  gof_omit = "Std.Errors|by|ngroup|ntime|type"
)


# графики
ggdid(dynamic_effects_revenue, 
      title = "Эффект выигрышей на выручку") +
  theme_minimal() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "gray50") +
  labs(x = "Годы относительно первого выигрыша", y = "Эффект на Log(Выручка)")

ggdid(dynamic_effects_profit, 
      title = "Эффект выигрышей на прибыль") +
  theme_minimal() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "gray50") +
  labs(x = "Годы относительно первого выигрыша", y = "Эффект на Прибыль") +
  scale_y_continuous(labels = scales::comma) 

ggdid(dynamic_effects_assets, 
      title = "Эффект выигрышей на основные средства") +
  theme_minimal() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "gray50") +
  labs(x = "Годы относительно первого выигрыша", y = "Эффект на Log(Основные средства)")



# Данные закупки ЭЛЕКТРО ----------------------------------------------------------

folder_path <- "C:/Users/Angelina Smirnova/Desktop/procure_electro"

# Получаем список всех CSV файлов
all_files_electro <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)

# Функция для обработки одного файла
process_file <- function(file_path) {
  # Читаем файл
  data <- read.csv(file_path, 
                   fileEncoding = "Windows-1251",
                   sep = ";",
                   stringsAsFactors = FALSE)
  
  # Убираем кавычки
  data_clean <- as.data.frame(lapply(data, function(x) {
    if(is.character(x)) gsub("'", "", x) else x
  }))
  
  # Переименовываем колонки
  colnames(data_clean) <- c(
    "contract_number_reestr", "buyer", "buyer_inn", "buyer_kpp", "budget_level",
    "budget_source", "budget_type", "procurement_type", "number_notice",
    "supplier_selection_date", "contract_basis_document", "contract_date",
    "contract_number", "contract_object", "contract_price", "budget_kod",
    "kosgy", "kvr", "ikz", "object_name", "object_kod", "object_price",
    "object_q", "object_total_price", "supplier_name", "supplier_inn",
    "supplier_kpp", "last_change_date", "contract_execution_date"
  )
  
  # Преобразуем типы данных
  data_clean <- data_clean %>%
    mutate(
      contract_price = as.numeric(gsub("\\s", "", gsub(",", ".", contract_price))),
      object_price = as.numeric(gsub("\\s", "", object_price)),
      object_q = as.numeric(object_q),
      object_total_price = as.numeric(object_total_price),
      
      supplier_selection_date = as.Date(supplier_selection_date, format = "%d.%m.%Y"),
      contract_date = as.Date(contract_date, format = "%d.%m.%Y"), 
      contract_execution_date = as.Date(contract_execution_date, format = "%d.%m.%Y"),
      last_change_date = as.Date(substr(last_change_date, 1, 10), format = "%d.%m.%Y")
    )
  
  return(data_clean)
}

# Обрабатываем все файлы и объединяем
combined_data_electro <- do.call(rbind, lapply(all_files_electro, process_file))

# Объединяем записи по контрактам
procurement_merged_electro <- combined_data_electro %>%
  group_by(contract_number_reestr) %>%
  summarize(
    # Статические переменные (берем первую запись)
    buyer = first(buyer),
    buyer_inn = first(buyer_inn),
    buyer_kpp = first(buyer_kpp),
    budget_level = first(budget_level),
    budget_source = first(budget_source),
    budget_type = first(budget_type),
    procurement_type = first(procurement_type),
    number_notice = first(number_notice),
    supplier_selection_date = first(supplier_selection_date),
    contract_basis_document = first(contract_basis_document),
    contract_date = first(contract_date),
    contract_number = first(contract_number),
    contract_object = first(contract_object),
    contract_price = first(contract_price),
    budget_kod = first(budget_kod),
    kosgy = first(kosgy),
    kvr = first(kvr),
    ikz = first(ikz),
    supplier_name = first(supplier_name),
    supplier_inn = first(supplier_inn),
    supplier_kpp = first(supplier_kpp),
    last_change_date = first(last_change_date),
    contract_execution_date = first(contract_execution_date),
    # is_ip = first(is_ip),
    
    # Агрегированные переменные
    object_q = sum(object_q, na.rm = TRUE),
    object_total_price = sum(object_total_price, na.rm = TRUE),
    
    # Переменные с особыми правилами
    object_price = sum(object_total_price, na.rm = TRUE) / sum(object_q, na.rm = TRUE),
    object_kod = first(object_kod),
    object_name = "закупка"
  ) %>%
  ungroup()

# очистка данных виды закупки  --------------------------------------------------
# посмотрим какие окпд2 есть
procurement_merged_electro %>% 
  group_by(object_kod) %>%
  summarise(
    n = n()) %>%
  print(n = 1000)

# часть закупок химии я выгрузила в электричество (2020 год), поэтому достанем отсюда их сразу
procurement_chemestry_2020 <- procurement_merged_electro %>%
  filter(grepl("^20", object_kod))

# write.csv(procurement_chemestry_2020, "C:/Users/Angelina Smirnova/Desktop/procurement_chemestry_2020.csv",
#           row.names = FALSE, fileEncoding = "UTF-8")

procurement_merged_not_filtered <- procurement_merged 

procurement_merged_electro <- procurement_merged_electro %>%
  filter(grepl("^35", object_kod))

procurement_merged <- procurement_merged_electro
# посмотрим какие окпд2 есть
procurement_merged %>% 
  group_by(object_kod) %>%
  summarise(
    n = n()) %>%
  print(n = 1000)

# только у малого бизнеса
procurement_company_h1 %>%
  filter(is_small==1) %>%
  group_by(object_kod) %>%
  summarise(
    n = n()) %>%
  print(n = 1000)

# Компании из Спарка все ------------------------------------------------------

# folder_path_comp <- "C:/Users/Angelina Smirnova/Desktop/spark2"
# 
# # Получаем список всех CSV файлов
# all_files_comp <- list.files(folder_path_comp, full.names = TRUE)

# Функция для преобразования широкого формата в длинный
transform_to_long_format <- function(data) {
  # Идентификатор фирмы
  id_var <- "Код налогоплательщика"
  
  # Определяем переменные с годами и без годов
  all_vars <- names(data)
  year_pattern <- "^202[0-4]"
  dynamic_vars <- all_vars[grepl(year_pattern, all_vars)]
  static_vars <- all_vars[!grepl(year_pattern, all_vars)]
  static_vars <- static_vars[static_vars != ""]
  
  # Сначала преобразуем все динамические переменные в character
  data <- data %>%
    mutate(across(all_of(dynamic_vars), as.character))
  
  # Преобразуем в длинный формат с правильным разделителем
  long_data <- data %>%
    select(all_of(static_vars), all_of(dynamic_vars)) %>%
    pivot_longer(
      cols = all_of(dynamic_vars),
      names_to = "temp",
      values_to = "value"
    ) %>%
    separate(temp, into = c("year", "metric"), sep = ", ", extra = "merge") %>%
    pivot_wider(
      names_from = "metric",
      values_from = "value"
    )
  
  return(long_data)
}


spark_data <-  function(file_path) {
  data <- read_excel(file_path, guess_max = 100000)
  long_data <- transform_to_long_format(data)
  
  # Переименовываем колонки
  colnames(long_data) <- c(
    "N", "company_name", "registration_number", "short_name", "long_name",
    "address", "manager", "manager_post", "manager_inn", "telephone",
    "email", "website", "registration_date", "years_of_life", "liquidation_date",
    "status", "soowners", "inn", "kod_stat", "region", "industry", "org_form",
    "own_form", "gossector_flag", "kod_reason", "previous_inn", "ido",
    "ifr", "ipd", "sro", "procurement_object", "size", "nalog_regime", "year",
    "employers_number",
    "earnings", "costs", "nalog", "fixed_assets",
    "non_current_assets", "net_assets", "current_assets", "assets",
    "longterm_obligations", "shortterm_obligations", "revenue", "sales_cost",
    "gross_profit", "commercial_costs", "administrative_costs", "profit_from_sales",
    "sales_profitability", "ROA"
  )
  
  # Преобразуем типы данных
  long_data <- long_data %>%
    mutate(
      employers_number = as.numeric(employers_number),
      earnings = as.numeric(earnings),
      costs = as.numeric(costs),
      nalog = as.numeric(nalog),
      fixed_assets = as.numeric(fixed_assets),
      non_current_assets = as.numeric(non_current_assets),
      net_assets = as.numeric(net_assets),
      current_assets = as.numeric(current_assets),
      assets = as.numeric(assets),
      longterm_obligations = as.numeric(longterm_obligations),
      shortterm_obligations = as.numeric(shortterm_obligations),
      revenue = as.numeric(revenue),
      sales_cost = as.numeric(sales_cost),
      gross_profit = as.numeric(gross_profit),
      commercial_costs = as.numeric(commercial_costs),
      administrative_costs = as.numeric(administrative_costs),
      profit_from_sales = as.numeric(profit_from_sales),
      sales_profitability = as.numeric(sales_profitability),
      ROA = as.numeric(ROA),
      years_of_life = as.numeric(years_of_life),
      year = as.numeric(year),
      
      registration_date = as.Date(registration_date, format = "%d.%m.%Y"),
      liquidation_date = as.Date(liquidation_date, format = "%d.%m.%Y")
    )
  
  return(long_data)
}


file_electro <-  "C:/Users/Angelina Smirnova/Desktop/spark2/СПАРК_electro.xlsx"
file_electro_torg <-  "C:/Users/Angelina Smirnova/Desktop/spark2/СПАРК_electro_torg.xlsx"

data_electro <- spark_data(file_electro)
data_electro_torg <- spark_data(file_electro_torg)

all_company <- rbind(data_electro_torg, data_electro)

# datasummary( data_prod$earnings ~   Mean + Median+ SD+ Min + Max, data = data_prod) 
# datasummary( data_torg$earnings ~   Mean + Median+ SD+ Min + Max, data = data_torg) 
# str(all_company)

# компании для гипотезы по закупкам ----
# Получаем список уникальных supplier_inn для выгрузки спарка
unique_suppliers3 <- procurement_merged %>%
 distinct(supplier_inn) %>%
   filter(!is.na(supplier_inn))
# 
# # Сохраняем на компьютер
 write.csv(unique_suppliers3, "C:/Users/Angelina Smirnova/Desktop/unique_suppliers3.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

file_procure <-  "C:/Users/Angelina Smirnova/Desktop/spark2/СПАРК_electro_procure.xlsx"

data_procure <- spark_data(file_procure)

# Подготовка данных к описательным --------------------------------------------
# берем только, компании, которые действовали на 31.12.2024
all_company_2024 <- all_company %>% filter(is.na(liquidation_date) | liquidation_date < as.Date("2024-12-31"))
# фильтруем год
all_company_2024 <- all_company_2024 %>%
  group_by(inn) %>%
  filter(year == max(year)) %>%  # берем максимальный год (2024)
  slice(1) %>%  # на случай дубликатов берем первую запись
  ungroup()

# Объединяем данные по ИНН поставщика
procurement_company <- procurement_merged %>%
  left_join(all_company_2024, by = c("supplier_inn" = "inn"))

# Создаем переменную is_small
procurement_company <- procurement_company %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0)))

# gg_miss_var(procurement_company)

# Описательные статистики компаний отралси, выигрывавшие закупки, не только СМП -------------------------------------------------
# str(procurement_company)
# крайне много пропусков по кол-ву сотрудников, поэтому не берем
for_statistics <- dplyr::select(procurement_company, 
                                c('object_q',
                                  'contract_price',
                                  'years_of_life', 
                                  'employers_number',
                                  'revenue', 'fixed_assets', 'profit_from_sales',
                                  'is_small'
                                ))

for_statistics <- na.omit(for_statistics)

for_statistics_cor <- for_statistics
corrplot(cor(for_statistics_cor))

# Корреляционная матрица с настройками:
tab_corr(for_statistics_cor, wrap.labels = 10,
         CSS = list(
           css.thead = " font-style:italic; font-weight:normal; border-top:double black;
border-bottom:1px solid black; padding:0.2cm; ",
           css.firsttablecol = "font-style:italic; text-align:center; padding:0.1cm; "))

#табличка описательных статистик
datasummary( All(for_statistics_cor) ~   Mean + Median+ SD+ Min + Max, data = for_statistics) 

# --- то же самое для компаний, не выигравших закупку: ---- 
# Объединяем данные по ИНН поставщика
all_company_no_procurement <- all_company_2024 %>%
  anti_join(procurement_merged, by = c("inn" = "supplier_inn"))

# Создаем переменную is_small
all_company_no_procurement <- all_company_no_procurement %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0)))
# gg_miss_var(all_company_no_procurement)

for_statistics_no_proc <- dplyr::select(all_company_no_procurement, 
                                        c(
                                          'years_of_life', 
                                          'employers_number',
                                          'revenue', 'fixed_assets','profit_from_sales',
                                          # 'ROA', 
                                          'is_small'))

for_statistics_no_proc <- na.omit(for_statistics_no_proc)

corrplot(cor(for_statistics_no_proc))

# Корреляционная матрица
tab_corr(for_statistics_no_proc, wrap.labels = 10,
         CSS = list(
           css.thead = " font-style:italic; font-weight:normal; border-top:double black;
border-bottom:1px solid black; padding:0.2cm; ",
           css.firsttablecol = "font-style:italic; text-align:center; padding:0.1cm; "))

#табличка описательных статистик
datasummary( All(for_statistics_no_proc) ~   Mean + Median+ SD+ Min + Max, data = for_statistics_no_proc) 

# Графики по закупкам -----------------------------------------------------------------
str(procurement_company)
# сейчас year - это 2024, если есть данные по компании победителю в спарк и НА, если нет, 
# берем данные по компаниям, ктоорые выигрывали закупки (не только мебельные)
data_proc_2024 <- data_procure %>%
  filter(year == 2024) 

# Объединяем данные по ИНН поставщика
procurement_company_h1 <- procurement_merged %>%
  left_join(data_proc_2024, by = c("supplier_inn" = "inn")) %>%
  mutate(year = year(contract_date))%>%
  filter(year %in% 2020:2023)

# Создаем переменную is_small
procurement_company_h1 <- procurement_company_h1 %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0)))

# заменяем на год закупки
for_graph <- procurement_company_h1 %>%
  select(object_q, contract_price, is_small, year) %>%
  na.omit()

# Суммарный объем закупок мебели у малого бизнеса за 2020-2023
plot1 <- for_graph %>%
  filter(is_small == 1) %>%
  group_by(year) %>%
  summarise(total_volume = sum(contract_price, na.rm = TRUE)) %>%
  ggplot(aes(x = factor(year), y = total_volume)) +
  geom_col(fill = "steelblue") +
  labs(title = "Суммарный объем закупок электричества у малого бизнеса",
       x = "Год", y = "Объем закупок, руб") +
  theme_minimal() +
  scale_y_continuous(labels = scales::comma)  

print(plot1)

# Суммарный объем закупок мебели у всего бизнеса за 2020-2023
plot2 <- for_graph %>%
  group_by(year) %>%
  summarise(total_volume = sum(contract_price, na.rm = TRUE)) %>%
  ggplot(aes(x = factor(year), y = total_volume)) +
  geom_col(fill = "darkblue") +
  labs(title = "Суммарный объем закупок электричества у всего бизнеса",
       x = "Год", y = "Объем закупок, руб") +
  theme_minimal() + scale_y_continuous(labels = scales::comma) 
print(plot2) 

# Суммарный объем закупок мебели у крупного и среднего бизнеса за 2020-2023
plot3 <- for_graph %>%
  filter(is_small == 0) %>%
  group_by(year) %>%
  summarise(total_volume = sum(contract_price, na.rm = TRUE)) %>%
  ggplot(aes(x = factor(year), y = total_volume)) +
  geom_col(fill = "darkblue") +
  labs(title = "Суммарный объем закупок электричества у среднего и крупного бизнеса",
       x = "Год", y = "Объем закупок, руб") +
  theme_minimal() +
  scale_y_continuous(labels = scales::comma)  
print(plot3)

# Количество победителей закупок в разрезе размера компаний по годам
plot4 <- for_graph %>%
  mutate(company_size = ifelse(is_small == 1, "Малые", "Средние и Крупные")) %>%
  count(year, company_size) %>%
  ggplot(aes(x = factor(year), y = n, fill = company_size)) +
  geom_col(position = "dodge") + 
  scale_fill_manual(values = c("Средние и Крупные" = "darkblue", "Малые" = "steelblue")) +
  labs(title = "Количество побед в закупках электричества по размеру компаний",
       x = "Год", y = "Количество побед", fill = "Размер компании") +
  theme_minimal()
print(plot4)

# Объем закупок в разрезе размера компаний по годам
plot5 <- for_graph %>%
  mutate(company_size = ifelse(is_small == 1, "Малые", "Средние и Крупные")) %>%
  group_by(year, company_size) %>%
  summarise(total_volume = sum(contract_price, na.rm = TRUE)) %>%
  ggplot(aes(x = factor(year), y = total_volume, fill = company_size)) +
  geom_col(position = "dodge") + 
  scale_fill_manual(values = c("Средние и Крупные" = "darkblue", "Малые" = "steelblue")) +
  labs(title = "Объем закупок электричества по размеру компаний",
       x = "Год", y = "Объем закупок", fill = "Размер компании") +
  theme_minimal() +
  scale_y_continuous(labels = scales::comma)
print(plot5)

# график распределения закупок по году на примере 2023 года

plot6 <- procurement_merged %>%
  filter(year(contract_date) == 2023) %>%
  count(contract_date) %>%
  ggplot(aes(x = contract_date, y = n)) +
  geom_col(fill = "darkblue") +
  scale_x_date(date_breaks = "1 month", date_labels = "%b %Y") +
  labs(title = "Распределение закупок по дням в 2023 году",
       x = "Месяц", y = "Количество закупок") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_y_continuous(labels = scales::comma)
print(plot6)

# Ящики с усами по переменным и выбросы ----------
p1 <- ggplot(for_graph, aes(x = "", y = contract_price)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Цена контракта", y = "Цена (руб)", x = "") +
  theme_minimal()

print(p1)

boxplot(for_graph$contract_price,
        main = "Распределение цены контракта",
        ylab = "Цена контракта",
        xlab = "",
        col = "steelblue",
        border = "darkblue")

# Ящик с усами для object_q  
p2 <- ggplot(for_graph, aes(x = "", y = object_q)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Количество объектов", y = "Количество", x = "") +
  theme_minimal()
print(p2)

# for_graph - датасет только по закупкам, создаем for_graph_comp - только по компаниям
for_graph_comp <- all_company %>%
  select(employers_number,
         revenue, fixed_assets,profit_from_sales, year) %>% na.omit()

ggplot(for_graph_comp, aes(x = "", y = revenue)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Выручка", y = "Количество", x = "") +
  theme_minimal()

ggplot(for_graph_comp, aes(x = "", y = fixed_assets)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Основные средства", y = "Количество", x = "") +
  theme_minimal()

ggplot(for_graph_comp, aes(x = "", y = profit_from_sales)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Прибыль от продаж", y = "Количество", x = "") +
  theme_minimal()

ggplot(for_graph_comp, aes(x = "", y = employers_number)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Количество сотрудников", y = "Количество", x = "") +
  theme_minimal()
# тут не вижу смысл очищать, так как выбросы - это крупные компании

# Данные для Гипотезы 2: есть ли эффект на вероятность победы в закупке? -------------
# собираем датасет
# год не имеет значения, по всем компаниям есть 5 лет (где-то просто НА),а нам нужен только размер
# берем данные по компаниям, ктоорые выигрывали закупки (не только мебельные)
data_proc_2024 <- data_procure %>%
  filter(year == 2024) 
# str(procurement_company_h1)
# str(data_proc_2024)

# Объединяем данные по ИНН поставщика
procurement_company_h1 <- procurement_merged %>%
  left_join(data_proc_2024, by = c("supplier_inn" = "inn")) %>%
  mutate(year = year(contract_date))%>%
  filter(year %in% 2020:2023)

# Создаем переменную is_small
procurement_company_h1 <- procurement_company_h1 %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0)))

# str(procurement_company_h1)
# Создаем переменные для логита и разрывной регрессии
procurement_company_rdd <- procurement_company_h1 %>%
  mutate(
    time_from_reform = as.numeric(contract_date - as.Date("2022-01-01")),
    post_2022 = ifelse(time_from_reform >= 0, 1, ifelse(is.na(contract_date), NA, 0)),
    contract_price_log = log(contract_price + 1),
    procurement_type_f = as.factor(procurement_type),
    region_f = as.factor(region))

sum(is.na(procurement_company_h1$is_small))
# пропусков х до и 50165 после выгрузки спарка по списку инн из контрактов

# Функция для удаления выбросов по IQR
remove_outliers_iqr <- function(data, column, multiplier) {
  q <- quantile(data[[column]], c(0.25, 0.75), na.rm = TRUE)
  iqr <- q[2] - q[1]
  lower <- q[1] - multiplier * iqr
  upper <- q[2] + multiplier * iqr
  
  data[data[[column]] >= lower & data[[column]] <= upper, ]
}

# Применяем очистку последовательно
procurement_clean <- procurement_company_rdd

# Очистка по contract_price_log
procurement_clean <- remove_outliers_iqr(procurement_clean, "contract_price_log", multiplier = 3)

# Очистка по object_q - игнорируем из-за специфики закупок + иначе удаляем слишком много

procurement_company_rdd <- procurement_clean 

# Сам логит ---------------------------------------------------------------

# str(procurement_company_rdd)
# не добавляю фиксированные эффекты года из-за мультиколл с пост_2022

logit_model_contract <- glm(is_small ~ post_2022 + object_q + contract_price_log + 
                              procurement_type_f,
                            family = binomial(link = "logit"),
                            data = procurement_company_rdd)
summary(logit_model_contract)
# Красивый вывод логит модели
stargazer(logit_model_contract, 
          type = "html",
          title = "Логит модель: Вероятность победы малого предприятия",
          dep.var.labels = "Победа малого предприятия (is_small = 1)",
          covariate.labels = c("После 2022 года", 
                               "Количество объектов в закупке",
                               "Лог цены контракта"),
          omit = c("procurement_type_f"),
          omit.labels = c("Способ определения поставщика (дамми)"),
          notes = "Контроль: тип закупки")

# Разрывная регрессия ----
# используем её, так как из-за мильтуколлинеарности с пост_2022 не можем добавить дамми года, 
# которые должны включат в себя другие изменения в экономике, 
# которые могли повлиять на вероятность победы МБ

str(procurement_company_rdd)
# Автоматический выбор ширины окна
bw_selector <- rdbwselect(y = procurement_company_rdd$is_small,
                          x = procurement_company_rdd$time_from_reform,
                          c = 0)
print(bw_selector)
summary(bw_selector)
bw_selector$bws[1]
# Разрывная регрессия с оптимальным окном и контролями
# не беру регион, потому что это регион компании, а не закупки + по нему НА)
rd_model1 <- rdrobust(y = procurement_company_rdd$is_small,
                      x = procurement_company_rdd$time_from_reform,
                      c = 0,
                      covs = cbind(procurement_company_rdd$object_q,
                                   procurement_company_rdd$contract_price_log,
                                   # as.numeric(procurement_company_rdd$region_f),
                                   as.numeric(procurement_company_rdd$procurement_type_f)
                      ),
                      h = bw_selector$bws[1])  # используем оптимальную ширину

summary(rd_model1)


rdplot(y = procurement_company_rdd$is_small,
       x = procurement_company_rdd$time_from_reform,
       c = 0,
       title = "Эффект реформы на вероятность закупок у малого бизнеса",
       x.label = "Время от повышения нормы закупок у СМП (дни)",
       y.label = "Вероятность закупок у СМП",
       col.dots = "steelblue",
       col.lines = "darkred")

# Разрывная регрессия с окном ±1 год
rd_model_1year <- rdrobust(y = procurement_company_rdd$is_small,
                           x = procurement_company_rdd$time_from_reform,
                           c = 0,
                           covs = cbind(procurement_company_rdd$object_q,
                                        procurement_company_rdd$contract_price_log,
                                        # as.numeric(procurement_company_rdd$region_f),
                                        as.numeric(procurement_company_rdd$procurement_type_f)),
                           h = 365) 

summary(rd_model_1year)

# проверка робастности
# Половина оптимального окна
rdd_half <- rdrobust(y = procurement_company_rdd$is_small,
                     x = procurement_company_rdd$time_from_reform,
                     c = 0,
                     covs = cbind(procurement_company_rdd$object_q,
                                  procurement_company_rdd$contract_price_log,
                                  # as.numeric(procurement_company_rdd$region_f),
                                  as.numeric(procurement_company_rdd$procurement_type_f)),
                     h = (bw_selector$bws[1] * 0.5))
summary(rdd_half)

# Двойное окно 
rdd_double <- rdrobust(y = procurement_company_rdd$is_small,
                       x = procurement_company_rdd$time_from_reform,
                       c = 0,
                       h = bw_selector$bws[1] * 2)
summary(rdd_double)

# Дополнительно: проверка с разными ядрами
rd_model_uniform <- rdrobust(y = procurement_company_rdd$is_small,
                             x = procurement_company_rdd$time_from_reform,
                             c = 0,
                             covs = cbind(procurement_company_rdd$object_q,
                                          procurement_company_rdd$contract_price_log,
                                          # as.numeric(procurement_company_rdd$region_f),
                                          as.numeric(procurement_company_rdd$procurement_type_f)),
                             h = bw_selector$bws[1],
                             kernel = "uniform")

rd_model_epanechnikov <- rdrobust(y = procurement_company_rdd$is_small,
                                  x = procurement_company_rdd$time_from_reform, 
                                  c = 0,
                                  h = bw_selector$bws[1],
                                  kernel = "epanechnikov")


# Список моделей
models <- list(
  "Оптимальное окно" = rd_model1,
  "Половина оптимального окна" = rdd_half,
  "Удвоенное оптимальное окно" = rdd_double,
  # "Окно ±1 год" = rd_model_1year,
  "Равномерное ядро" = rd_model_uniform,
  "Ядро Епанечникова" = rd_model_epanechnikov
)

# Вывод результатов в таблицу
results <- data.frame(
  Модель = names(models),
  Эффект = sapply(models, function(m) round(m$coef[1], 4)),
  P_значение = sapply(models, function(m) round(m$pv[1], 4)),
  Наблюдения = sapply(models, function(m) paste0(m$N_h[1], "/", m$N_h[2]))
)

# Добавляем звездочки значимости
results$Значимость <- sapply(results$P_значение, function(p) {
  ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.1, "*", "")))
})

print(results)

# Плацебо
rd_model_pl180 <- rdrobust(y = procurement_company_rdd$is_small,
                           x = procurement_company_rdd$time_from_reform,
                           c = 180,
                           covs = cbind(procurement_company_rdd$object_q,
                                        procurement_company_rdd$contract_price_log,
                                        # as.numeric(procurement_company_rdd$region_f),
                                        as.numeric(procurement_company_rdd$procurement_type_f)
                           ),
                           h = bw_selector$bws[1]) 

rd_model_pl_180 <- rdrobust(y = procurement_company_rdd$is_small,
                            x = procurement_company_rdd$time_from_reform,
                            c = -180,
                            covs = cbind(procurement_company_rdd$object_q,
                                         procurement_company_rdd$contract_price_log,
                                         # as.numeric(procurement_company_rdd$region_f),
                                         as.numeric(procurement_company_rdd$procurement_type_f)
                            ),
                            h = bw_selector$bws[1]) 

rd_model_pl90 <- rdrobust(y = procurement_company_rdd$is_small,
                          x = procurement_company_rdd$time_from_reform,
                          c = 90,
                          covs = cbind(procurement_company_rdd$object_q,
                                       procurement_company_rdd$contract_price_log,
                                       # as.numeric(procurement_company_rdd$region_f),
                                       as.numeric(procurement_company_rdd$procurement_type_f)
                          ),
                          h = bw_selector$bws[1]) 

rd_model_pl_90 <- rdrobust(y = procurement_company_rdd$is_small,
                           x = procurement_company_rdd$time_from_reform,
                           c = -90,
                           covs = cbind(procurement_company_rdd$object_q,
                                        procurement_company_rdd$contract_price_log,
                                        # as.numeric(procurement_company_rdd$region_f),
                                        as.numeric(procurement_company_rdd$procurement_type_f)
                           ),
                           h = bw_selector$bws[1])

models_pl <- list(
  "+ 180" = rd_model_pl180,
  "- 180" = rd_model_pl_180,
  "+ 90" = rd_model_pl90,
  "- 90" = rd_model_pl_90
)

# Вывод результатов в таблицу
results_pl <- data.frame(
  Модель = names(models_pl),
  Эффект = sapply(models_pl, function(m) round(m$coef[1], 4)),
  P_значение = sapply(models_pl, function(m) round(m$pv[1], 4)),
  Наблюдения = sapply(models_pl, function(m) paste0(m$N_h[1], "/", m$N_h[2]))
)

# Добавляем звездочки значимости
results_pl$Значимость <- sapply(results_pl$P_значение, function(p) {
  ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.1, "*", "")))
})

print(results_pl)

# Данные Гипотеза 1: есть ли эффект от закупок на финансовые показатели к --------

# данные по контрактам: procurement_merged
# данные по компаниям по годам: all_company

# Создаем датасет с фактами побед в госзакупках
procurement_wins <- procurement_merged %>%
  mutate(year_of_win = year(contract_date)) %>%
  filter(year_of_win %in% 2020:2023) %>%
  group_by(supplier_inn, year_of_win) %>%
  summarise(
    win_count = n(),  # количество побед в году
    total_contract_amount = sum(contract_price, na.rm = TRUE)  # общая сумма контрактов
  ) %>%
  ungroup() %>%
  mutate(has_win = 1)  # факт победы = 1


# описательные статистики:
datasummary( All(procurement_wins)  ~   Mean + Median+ SD+ Min + Max, data = procurement_wins) 

# теперь только с первым годом победы
procurement_wins <- procurement_merged %>%
  mutate(year_of_win = year(contract_date)) %>%
  filter(year_of_win %in% 2020:2023) %>%
  group_by(supplier_inn) %>%
  summarise(
    first_year_of_win = min(year_of_win, na.rm = TRUE),   # первый год победы
    win_count = n(),                                # общее количество побед за все годы
    total_contract_amount = sum(contract_price, na.rm = TRUE),  # общая сумма контрактов
    .groups = "drop"
  ) %>%
  mutate(has_win = 1)   # индикатор наличия побед
# str(all_company)
# str(procurement_wins)
sum(is.na(procurement_wins$supplier_inn))

all_company$year <- as.numeric(all_company$year)

class(all_company$inn)
class(procurement_wins$supplier_inn)

# Присоединяем к all_company
all_company_with_wins <- all_company %>%
  left_join(procurement_wins, by = c("inn" = "supplier_inn")) %>%
  # Заменяем NA на 0 где нет побед
  mutate(
    has_win = ifelse(is.na(has_win), 0, has_win),
    win_count = ifelse(is.na(win_count), 0, win_count),
    total_contract_amount = ifelse(is.na(total_contract_amount), 0, total_contract_amount)
  ) 

sum(is.na(all_company$inn))
sum(is.na(all_company_with_wins$inn))

str(all_company_with_wins)
mean(all_company_with_wins$has_win)

# компаний выигрывали в 5115 наблюдений по или 690 электрических компаний
all_company_with_wins %>%
  filter(has_win == 1) %>%
  distinct(inn) %>%
  nrow()


# статистики:
all_company_with_wins %>%
  group_by(industry) %>%
  summarise(
    n = n(),
    per_cent_of_winners = mean(has_win, na.rm = TRUE)*100,
    total_winners = sum(has_win, na.rm = TRUE),
    win_count = sum(win_count, na.rm = TRUE),
    mean_total_contract_amount = sum(total_contract_amount)
  )


all_company_with_wins <- all_company_with_wins %>%
  mutate(
    log_revenue = ifelse(revenue >=0, log(revenue + 1), NA),  # логарифм выручки
    log_employers = ifelse(employers_number >=0, log(employers_number + 1), NA), # логарифм количества сотрудников  
    log_fixed_assets = ifelse(fixed_assets >= 0, log(fixed_assets+1), NA)  # логарифм основных средств
  )


# Создаем Тритмент - 2022 год для Гипотезы 3 -----------------------------------------------------
# и отбираем только смп
all_company_with_wins <- all_company_with_wins %>%
  mutate(
    treatment = ifelse(has_win == 1, 1, 0),
    post = ifelse(year >= 2022, 1, 0),
    # для Diff-in-Diff
    did = treatment * post
  ) %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0)))%>% 
  filter(is_small == 1)


# Гипотеза 3: влияние реформы на компанию - заведомо ноль шансов на значимость --------
# all_company_with_wins - датасет где есть факт победы/нет компании в закупке, но без фильтра по году выигрыша (т.е. 2020 не убрала)

gg_miss_var(all_company_with_wins)


# очистка от выбросов
# all_company_with_wins_clean <- dplyr::select(all_company_with_wins, c('log_revenue', 'year', 'treatment', 'profit_from_sales',
# 'log_fixed_assets', 'industry', 'region', 'did'))

# all_company_with_wins_clean <- na.omit(all_company_with_wins_clean)
all_company_with_wins_clean <-  all_company_with_wins
all_company_with_wins_clean <- remove_outliers_iqr(all_company_with_wins_clean, "log_revenue", multiplier = 1.5)
all_company_with_wins_clean <- remove_outliers_iqr(all_company_with_wins_clean, "log_fixed_assets", multiplier = 1.5)
all_company_with_wins_clean <- remove_outliers_iqr(all_company_with_wins_clean, "profit_from_sales", multiplier = 5)

all_company_with_wins_clean <- all_company_with_wins_clean %>%
  filter(!is.na(treatment))


all_company_with_wins_clean %>%
  filter(has_win == 1) %>%
  distinct(inn) %>%
  nrow()
# с очисткой остается  877 наблюдения с победами в закупках по 240 компании

# параллельность претрендов

# Проверка параллельных претрендов ДО 2022
pre_trend_data_2022 <- all_company_with_wins_clean %>%
  filter(year < 2022)  %>% # только годы до реформы
  select(year, log_revenue, treatment, profit_from_sales, log_fixed_assets)
# 4301 наблюдений

# есть данные по 2020 и по 2021, их не равное кол-во (1228 и 1253), 
# т.к. при очистке от выбросов также очистились НА)
table(pre_trend_data_2022$year)

# Претренды для выручки
pre_revenue_2022 <- lm(log_revenue ~ factor(year) * treatment, data = pre_trend_data_2022)
summary(pre_revenue_2022)

# Претренды для прибыли
pre_profit_2022 <- lm(profit_from_sales ~ factor(year) * treatment, data = pre_trend_data_2022)
summary(pre_profit_2022)

# Претренды для основных средств
pre_assets_2022 <- lm(log_fixed_assets ~ factor(year) * treatment, data = pre_trend_data_2022)
summary(pre_assets_2022)

# factor(year)2021:treatment незначим во всех моделях

pretrend_models <- list(pre_revenue_2022, pre_profit_2022, pre_assets_2022)
stargazer(pretrend_models, 
          type = "html",
          title = "Параллельность трендов до 2022 года",
          dep.var.labels = c("Log (Выручка)", "Прибыль", 
                             "Log (Основные средства)"),
          single.row = FALSE,
          no.space = TRUE,
          digits = 3)

# Претренды параллельны ура!!
pre_results <- data.frame(
  Переменная = c("Выручка", "Прибыль", "Основные средства"),
  P_Value_2021 = c(
    summary(pre_revenue_2022)$coefficients["factor(year)2021:treatment", 4],
    summary(pre_profit_2022)$coefficients["factor(year)2021:treatment", 4],
    summary(pre_assets_2022)$coefficients["factor(year)2021:treatment", 4]
  ))


print(pre_results)


# графики
# График 1: log_revenue
ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(log_revenue, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  labs(title = "Динамика log(Выручка)", x = "Год", y = "log(Выручка)", color = "Группа") +
  theme_minimal()
# с трендами
ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(log_revenue, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  # Добавляем линии тренда до и после 2022 года с доверительными интервалами
  geom_smooth(data = . %>% filter(year <= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  geom_smooth(data = . %>% filter(year >= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  labs(title = "Динамика log(Выручка)", x = "Год", y = "log(Выручка)", color = "Группа") +
  theme_minimal()

# График 2: profit_from_sales
ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(profit_from_sales, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  labs(title = "Динамика прибыли", x = "Год", y = "Прибыль", color = "Группа") +
  theme_minimal()

ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(profit_from_sales, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  # Добавляем линии тренда до и после 2022 года с доверительными интервалами
  geom_smooth(data = . %>% filter(year <= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  geom_smooth(data = . %>% filter(year >= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  labs(title = "Динамика прибыли", x = "Год", y = "Прибыль", color = "Группа") +
  scale_y_continuous(labels = scales::comma) +
  theme_minimal()

# График 3: log_fixed_assets
ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(log_fixed_assets, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  labs(title = "Динамика log(Основные средства)", x = "Год", y = "log(Основные средства)", color = "Группа") +
  theme_minimal()

ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(log_fixed_assets, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  # Добавляем линии тренда до и после 2022 года с доверительными интервалами
  geom_smooth(data = . %>% filter(year <= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  geom_smooth(data = . %>% filter(year >= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  labs(title = "Динамика log(Основные средства)", x = "Год", y = "log(Основные средства)", color = "Группа") +
  theme_minimal()

# сама проверка Гипотезы 3 ----
did_models3 <- list()

# DiD для лог выручки
did_models3$revenue <- lm(log_revenue ~ did + post + treatment 
                          + log_employers + log_fixed_assets + profit_from_sales + years_of_life
                          + industry + region,
                          data = all_company_with_wins_clean)

# DiD для прибыли от продаж
did_models3$profit <- lm(profit_from_sales ~ did + post + treatment 
                         + log_revenue + log_employers + log_fixed_assets + years_of_life
                         + industry + region,
                         data = all_company_with_wins_clean)

# DiD для лог основных средств
did_models3$assets <- lm(log_fixed_assets ~ did + post + treatment 
                         + log_revenue + log_employers + profit_from_sales + years_of_life
                         + industry + region,
                         data = all_company_with_wins_clean)
vif(did_models3$revenue)
vif(did_models3$profit)
vif(did_models3$assets)
# мультиколлинеарности нет

modelsummary(did_models3, 
             title = "DiD Models",
             output =  "html",
             stars = TRUE,
             coef_omit = "^(industry|region)")

stargazer(did_models3, 
          type = "html",
          title = "Разность разностей: влияние реформы 2022 года",
          dep.var.labels = c("Log (Выручка)", "Прибыль", 
                             "Log (Основные средства)"),
          omit = c("region", "industry"),
          omit.labels = c("Регион (фикс. эффекты)", "Отрасль (фикс. эффекты)"),
          covariate.labels = c("После 2022 * Treatment",   # did
                               "После 2022",                       # post
                               "Treatment",                        # treatment
                               "Возраст компании",
                               "Log (Количество сотрудников)",    # log_employers
                               "Log (Выручка)",                    # log_revenue
                               "Прибыль",                          # profit_from_sales
                               "Log (Основные средства)"),         # log_fixed_assets
          order = c("did", "post", "treatment", "years_of_life","log_employers","log_revenue", 
                    "profit_from_sales", "log_fixed_assets"),
          single.row = FALSE,
          no.space = TRUE,
          digits = 3)

# Создаем Тритмент - выигрыш в закупке --------------------------------------------

all_company_with_wins_2 <- all_company_with_wins %>%
  mutate(
    treatment = ifelse(!is.na(first_year_of_win), 1, 0),
    post = ifelse(year >= first_year_of_win & !is.na(first_year_of_win), 1, 0),
    did = treatment * post)


all_company_with_wins_2 %>%
  group_by(first_year_of_win) %>%
  summarise(n_companies = n_distinct(inn))


# убираем компании, где первый выигрыш в 2020, т.к.к для них нет периода до
all_company_with_wins_filtered <- all_company_with_wins_2 %>%
  filter(is.na(first_year_of_win) | first_year_of_win != 2020)

# cat("Годы первых выигрышей:\n")
# table(all_company_with_wins_filtered$first_year_of_win, useNA = "always")

# Гипотеза 1 ступенчатый диф и условная параллельность претрендов ---------------------------

# Проверка: после оценки модели смотрим summary
# summary(att_gt_results)
# gg_miss_var(all_company_with_wins_2)

all_company_with_wins_filtered <- all_company_with_wins_2 %>%
  filter(is.na(first_year_of_win) | first_year_of_win != 2020) %>%
  mutate(
    inn = as.numeric(inn),
    first_year_of_win = ifelse(is.na(first_year_of_win), 0, first_year_of_win)) %>%
  select (treatment, post, did, inn, first_year_of_win, year, log_revenue, log_employers, 
          log_fixed_assets,
          profit_from_sales, industry, region, years_of_life) %>% 
  na.omit()

all_company_with_wins_filtered %>%
  group_by(first_year_of_win) %>%
  summarise(n_companies = n_distinct(inn))

check <-  all_company_with_wins_filtered %>%
  filter(first_year_of_win > 0) %>%  # Только обработанные компании
  group_by(inn) %>%
  summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    first_year_of_win,
    years_before_treatment = first_year_of_win - min_year,
    has_pre_period = years_before_treatment > 0
  ) %>%
  ungroup()

# удаляем компании, для которых нет предпериода
companies_to_remove <- all_company_with_wins_filtered %>%
  filter(first_year_of_win > 0) %>%
  group_by(inn) %>%
  summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE), 
    years_before_treatment = first_year_of_win - min_year,
  ) %>%
  ungroup() %>%
  filter(years_before_treatment <= 0) %>%
  pull(inn)

all_company_with_wins_filtered <- all_company_with_wins_filtered %>%
  filter(!inn %in% companies_to_remove)

# достаточно ли наблюдений в каждой группе?
treatment_check <- all_company_with_wins_filtered %>%
  group_by(first_year_of_win, year) %>%
  summarise(
    n_treated = sum(treatment == 1, na.rm = TRUE),
    n_control = sum(treatment == 0, na.rm = TRUE),
    .groups = "drop"
  ) 

print(treatment_check, n = Inf)  

all_company_with_wins_filtered %>%
  group_by(first_year_of_win) %>%
  summarise(n_companies = n_distinct(inn))

# считаем саму оценку  
att_results_revenue <- att_gt(
  yname = "log_revenue",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = all_company_with_wins_filtered,
  xformla = ~ log_employers  + years_of_life, 
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE 
)

summary(att_results_revenue)


att_results_profit <- att_gt(
  yname = "profit_from_sales",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = all_company_with_wins_filtered,
  xformla = ~ log_employers  + years_of_life,
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE
)

summary(att_results_profit)

att_results_assets <- att_gt(
  yname = "log_fixed_assets",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = all_company_with_wins_filtered,
  xformla = ~ log_employers + years_of_life,
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE
)

summary(att_results_assets)

# Мэтчинг Гипотеза 1  -------------------------------------------------------

# Берем для каждой компании самый ранний год появления
matching_data_pre <- all_company_with_wins_filtered %>%
  group_by(inn) %>%
  # filter(year == min_year)  %>%
  # Находим самый ранний год для каждой компании
  mutate(min_year = min(year)) %>%
  # Берем данные только за самый ранний год
  filter(year == min_year) %>%
  ungroup() %>%
  select(treatment, inn, log_revenue, log_employers, 
         log_fixed_assets,
         profit_from_sales, industry, region, years_of_life, min_year)

table(matching_data_pre$min_year)

# PSM мэтчинг
matched_result <- matchit(
  treatment ~ log_revenue + log_employers + 
    log_fixed_assets +
    profit_from_sales + industry + region + years_of_life,
  data = matching_data_pre,
  method = "nearest",    
  distance = "glm",      
  ratio = 1,             
  replace = FALSE)

summary(matched_result)
# Получаем мэтченные компании
matched_companies <- match.data(matched_result)$inn
matching_data_pre_after <- matching_data_pre %>%
  filter(inn %in% matched_companies) %>%
  group_by(inn) %>%
  ungroup()

# Создаем полную панель мэтченных компаний для staggered DiD
matched_panel_data <- all_company_with_wins_filtered %>%
  filter(inn %in% matched_companies) %>%
  group_by(inn) %>%
  ungroup()

# Проверяем результаты
summary(matched_result)
table(matched_panel_data$treatment)

# Выводим красивую таблицу результатов мэтчинга
tab <- CreateTableOne(vars = c("log_revenue", "log_employers", 
                               "log_fixed_assets",
                               "profit_from_sales",  "years_of_life"),
                      strata = "treatment", 
                      data = matching_data_pre,
                      factorVars = c("industry", "region"),
                      test = TRUE)
tab
print(tab, smd = TRUE)  # Standardized Mean Differences

tab_after <- CreateTableOne(vars = c("log_revenue", "log_employers", 
                                     "log_fixed_assets",
                                     "profit_from_sales",  "years_of_life"),
                            strata = "treatment", 
                            data = matching_data_pre_after,
                            factorVars = c("industry", "region"),
                            test = TRUE)
tab_after

# straggered DiD на мэтченных данных ----------------------------------------------------------

matched_panel_data <- matched_panel_data %>%
  mutate(inn = as.numeric(factor(inn)))

# достаточно ли наблюдений в каждой группе?
treatment_check <- matched_panel_data %>%
  group_by(first_year_of_win, year) %>%
  summarise(
    n_treated = sum(treatment == 1, na.rm = TRUE),
    n_control = sum(treatment == 0, na.rm = TRUE),
    .groups = "drop"
  ) 

print(treatment_check, n = Inf)  

matched_panel_data %>%
  group_by(first_year_of_win) %>%
  summarise(n_companies = n_distinct(inn))

# считаем саму оценку 
att_results_revenue <- att_gt(
  yname = "log_revenue",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = matched_panel_data,
  xformla = ~ log_employers  + years_of_life, 
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE 
)

summary(att_results_revenue)

att_results_profit <- att_gt(
  yname = "profit_from_sales",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = matched_panel_data,
  xformla = ~ log_employers  + years_of_life,
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE 
)

summary(att_results_profit)

att_results_assets <- att_gt(
  yname = "log_fixed_assets",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = matched_panel_data,
  xformla = ~ log_employers + years_of_life,
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE 
)

summary(att_results_assets)


# Результаты в динамике
dynamic_effects_revenue <- aggte(att_results_revenue, type = "dynamic")
dynamic_effects_profit <- aggte(att_results_profit, type = "dynamic")
dynamic_effects_assets <- aggte(att_results_assets, type = "dynamic")


models_did <- list(
  "Log(Выручка)" = dynamic_effects_revenue ,
  "Прибыль" = dynamic_effects_profit,
  "Log(Основные средства)" = dynamic_effects_assets)

# Красивый вывод через modelsummary
modelsummary(
  models_did,
  stars = TRUE,  # Включаем звездочки
  title = "Ступенчатая разность разностей: влияние выигрыша контракта в динамике",
  gof_omit = "Std.Errors|by|ngroup|ntime|type"
)


# Результаты по группам

# Агрегируем результаты
overall_revenue <- aggte(att_results_revenue, type = "group")
overall_profit <- aggte(att_results_profit, type = "group") 
overall_assets <- aggte(att_results_assets, type = "group")

models_did2 <- list(
  "Log(Выручка)" = overall_revenue,
  "Прибыль" = overall_profit,
  "Log(Основные средства)" = overall_assets)

# Красивый вывод через modelsummary
modelsummary(
  models_did2,
  stars = TRUE,  # Включаем звездочки
  title = "Ступенчатая разность разностей: влияние выигрыша контракта по группам",
  gof_omit = "Std.Errors|by|ngroup|ntime|type"
)


# графики
ggdid(dynamic_effects_revenue, 
      title = "Эффект выигрышей на выручку") +
  theme_minimal() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "gray50") +
  labs(x = "Годы относительно первого выигрыша", y = "Эффект на Log(Выручка)")

ggdid(dynamic_effects_profit, 
      title = "Эффект выигрышей на прибыль") +
  theme_minimal() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "gray50") +
  labs(x = "Годы относительно первого выигрыша", y = "Эффект на Прибыль") +
  scale_y_continuous(labels = scales::comma) 

ggdid(dynamic_effects_assets, 
      title = "Эффект выигрышей на основные средства") +
  theme_minimal() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "gray50") +
  labs(x = "Годы относительно первого выигрыша", y = "Эффект на Log(Основные средства)")



# Данные закупки ХИМИЯ ----------------------------------------------------------

# procurement_chemestry_2020 <- read.csv("C:/Users/Angelina Smirnova/Desktop/procurement_chemestry_2020.csv")

folder_path <- "C:/Users/Angelina Smirnova/Desktop/procure_chemestry"

# Получаем список всех CSV файлов
all_files <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)

# Функция для обработки одного файла
process_file <- function(file_path) {
  # Читаем файл
  data <- read.csv(file_path, 
                   fileEncoding = "Windows-1251",
                   sep = ";",
                   stringsAsFactors = FALSE)
  
  # Убираем кавычки
  data_clean <- as.data.frame(lapply(data, function(x) {
    if(is.character(x)) gsub("'", "", x) else x
  }))
  
  # Переименовываем колонки
  colnames(data_clean) <- c(
    "contract_number_reestr", "buyer", "buyer_inn", "buyer_kpp", "budget_level",
    "budget_source", "budget_type", "procurement_type", "number_notice",
    "supplier_selection_date", "contract_basis_document", "contract_date",
    "contract_number", "contract_object", "contract_price", "budget_kod",
    "kosgy", "kvr", "ikz", "object_name", "object_kod", "object_price",
    "object_q", "object_total_price", "supplier_name", "supplier_inn",
    "supplier_kpp", "last_change_date", "contract_execution_date"
  )
  
  # Преобразуем типы данных
  data_clean <- data_clean %>%
    mutate(
      contract_price = as.numeric(gsub("\\s", "", gsub(",", ".", contract_price))),
      object_price = as.numeric(gsub("\\s", "", object_price)),
      object_q = as.numeric(object_q),
      object_total_price = as.numeric(object_total_price),
      
      supplier_selection_date = as.Date(supplier_selection_date, format = "%d.%m.%Y"),
      contract_date = as.Date(contract_date, format = "%d.%m.%Y"), 
      contract_execution_date = as.Date(contract_execution_date, format = "%d.%m.%Y"),
      last_change_date = as.Date(substr(last_change_date, 1, 10), format = "%d.%m.%Y")
    )
  
  return(data_clean)
}

# Обрабатываем все файлы и объединяем
combined_data <- do.call(rbind, lapply(all_files, process_file))

# Объединяем записи по контрактам
procurement_merged <- combined_data %>%
  group_by(contract_number_reestr) %>%
  summarize(
    # Статические переменные (берем первую запись)
    buyer = first(buyer),
    buyer_inn = first(buyer_inn),
    buyer_kpp = first(buyer_kpp),
    budget_level = first(budget_level),
    budget_source = first(budget_source),
    budget_type = first(budget_type),
    procurement_type = first(procurement_type),
    number_notice = first(number_notice),
    supplier_selection_date = first(supplier_selection_date),
    contract_basis_document = first(contract_basis_document),
    contract_date = first(contract_date),
    contract_number = first(contract_number),
    contract_object = first(contract_object),
    contract_price = first(contract_price),
    budget_kod = first(budget_kod),
    kosgy = first(kosgy),
    kvr = first(kvr),
    ikz = first(ikz),
    supplier_name = first(supplier_name),
    supplier_inn = first(supplier_inn),
    supplier_kpp = first(supplier_kpp),
    last_change_date = first(last_change_date),
    contract_execution_date = first(contract_execution_date),
    # is_ip = first(is_ip),
    
    # Агрегированные переменные
    object_q = sum(object_q, na.rm = TRUE),
    object_total_price = sum(object_total_price, na.rm = TRUE),
    
    # Переменные с особыми правилами
    object_price = sum(object_total_price, na.rm = TRUE) / sum(object_q, na.rm = TRUE),
    object_kod = first(object_kod),
    object_name = "закупка"
  ) %>%
  ungroup()

procurement_merged <- rbind(procurement_merged, procurement_chemestry_2020)

# очистка данных виды закупки  --------------------------------------------------
# посмотрим какие окпд2 есть
procurement_merged %>% 
  group_by(object_kod) %>%
  summarise(
    n = n()) %>%
  print(n = 1000)

procurement_merged_not_filtered <- procurement_merged 

procurement_merged <- procurement_merged %>%
  filter(grepl("^20", object_kod))


# Компании из Спарка все ------------------------------------------------------

# folder_path_comp <- "C:/Users/Angelina Smirnova/Desktop/spark2"
# 
# # Получаем список всех CSV файлов
# all_files_comp <- list.files(folder_path_comp, full.names = TRUE)

# Функция для преобразования широкого формата в длинный
transform_to_long_format <- function(data) {
  # Идентификатор фирмы
  id_var <- "Код налогоплательщика"
  
  # Определяем переменные с годами и без годов
  all_vars <- names(data)
  year_pattern <- "^202[0-4]"
  dynamic_vars <- all_vars[grepl(year_pattern, all_vars)]
  static_vars <- all_vars[!grepl(year_pattern, all_vars)]
  static_vars <- static_vars[static_vars != ""]
  
  # Сначала преобразуем все динамические переменные в character
  data <- data %>%
    mutate(across(all_of(dynamic_vars), as.character))
  
  # Преобразуем в длинный формат с правильным разделителем
  long_data <- data %>%
    select(all_of(static_vars), all_of(dynamic_vars)) %>%
    pivot_longer(
      cols = all_of(dynamic_vars),
      names_to = "temp",
      values_to = "value"
    ) %>%
    separate(temp, into = c("year", "metric"), sep = ", ", extra = "merge") %>%
    pivot_wider(
      names_from = "metric",
      values_from = "value"
    )
  
  return(long_data)
}

spark_data <-  function(file_path) {
  data <- read_excel(file_path, guess_max = 100000)
  long_data <- transform_to_long_format(data)
  
  # Переименовываем колонки
  colnames(long_data) <- c(
    "N", "company_name", "registration_number", "short_name", "long_name",
    "address", "manager", "manager_post", "manager_inn", "telephone",
    "email", "website", "registration_date", "years_of_life", "liquidation_date",
    "status", "soowners", "inn", "kod_stat", "region", "industry", "org_form",
    "own_form", "gossector_flag", "kod_reason", "previous_inn", "ido",
    "ifr", "ipd", "sro", "procurement_object", "size", "nalog_regime", "year",
    "employers_number",
    "earnings", "costs", "nalog", "fixed_assets",
    "non_current_assets", "net_assets", "current_assets", "assets",
    "longterm_obligations", "shortterm_obligations", "revenue", "sales_cost",
    "gross_profit", "commercial_costs", "administrative_costs", "profit_from_sales",
    "sales_profitability", "ROA"
  )
  
  # Преобразуем типы данных
  long_data <- long_data %>%
    mutate(
      employers_number = as.numeric(employers_number),
      earnings = as.numeric(earnings),
      costs = as.numeric(costs),
      nalog = as.numeric(nalog),
      fixed_assets = as.numeric(fixed_assets),
      non_current_assets = as.numeric(non_current_assets),
      net_assets = as.numeric(net_assets),
      current_assets = as.numeric(current_assets),
      assets = as.numeric(assets),
      longterm_obligations = as.numeric(longterm_obligations),
      shortterm_obligations = as.numeric(shortterm_obligations),
      revenue = as.numeric(revenue),
      sales_cost = as.numeric(sales_cost),
      gross_profit = as.numeric(gross_profit),
      commercial_costs = as.numeric(commercial_costs),
      administrative_costs = as.numeric(administrative_costs),
      profit_from_sales = as.numeric(profit_from_sales),
      sales_profitability = as.numeric(sales_profitability),
      ROA = as.numeric(ROA),
      years_of_life = as.numeric(years_of_life),
      year = as.numeric(year),
      
      registration_date = as.Date(registration_date, format = "%d.%m.%Y"),
      liquidation_date = as.Date(liquidation_date, format = "%d.%m.%Y")
    )
  
  return(long_data)
}

file_chemestry <-  "C:/Users/Angelina Smirnova/Desktop/spark2/СПАРК_chemestry.xlsx"
file_chemestry_torg <-  "C:/Users/Angelina Smirnova/Desktop/spark2/СПАРК_chemestry_torg.xlsx"

data_chemestry <- spark_data(file_chemestry)
data_chemestry_torg <- spark_data(file_chemestry_torg)

all_company <-  rbind(data_chemestry, data_chemestry_torg)

# компании для гипотезы по закупкам ----
# Получаем список уникальных supplier_inn для выгрузки спарка
unique_suppliers_chemestry <- procurement_merged %>%
  distinct(supplier_inn) %>%
  filter(!is.na(supplier_inn))

file_procure <-  "C:/Users/Angelina Smirnova/Desktop/spark2/СПАРК_chemestry_procure.xlsx"

data_procure <- spark_data(file_procure)

data_procure %>% 
  group_by(industry) %>%
  summarise(
    n = n()) %>%
  print(n = 1000)

# Подготовка данных к описательным --------------------------------------------
# берем только, компании, которые действовали на 31.12.2024
all_company_2024 <- all_company %>% filter(is.na(liquidation_date) | liquidation_date < as.Date("2024-12-31"))
all_company %>% filter(!is.na(liquidation_date)) %>% 
  summarise(n = n())
# с датой ликвидации 21530
# фильтруем год
all_company_2024 <- all_company_2024 %>%
  group_by(inn) %>%
  filter(year == max(year)) %>%  # берем максимальный год (2024)
  slice(1) %>%  # на случай дубликатов берем первую запись
  ungroup()

# Объединяем данные по ИНН поставщика (без разницы к чему лефтджойнить, после очистки на одинаковый результат)
procurement_company <- all_company_2024 %>%
  left_join(procurement_merged, by = c("inn" = "supplier_inn"))

# Создаем переменную is_small
procurement_company <- procurement_company %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0)))

gg_miss_var(procurement_company)

# Описательные статистики компаний отралси, выигрывавшие закупки, не только СМП-------------------------------------------------
str(procurement_company)
# очень мало смердженных закупок с компаниями
for_statistics <- dplyr::select(procurement_company, 
                                c('object_q',
                                  'contract_price',
                                  'years_of_life', 
                                  'employers_number',
                                  'revenue', 'fixed_assets', 'profit_from_sales',
                                  'is_small', 
                                ))

gg_miss_var(for_statistics)
# это норма что сейчас большинство наблюдений удалиться (фильтруем только победителей закупок, а датасет закупочный)
for_statistics <- na.omit(for_statistics)

for_statistics_cor <- for_statistics
corrplot(cor(for_statistics_cor))

# Корреляционная матрица
tab_corr(for_statistics_cor, wrap.labels = 10,
         CSS = list(
           css.thead = " font-style:italic; font-weight:normal; border-top:double black;
border-bottom:1px solid black; padding:0.2cm; ",
           css.firsttablecol = "font-style:italic; text-align:center; padding:0.1cm; "))

#табличка описательных статистик
datasummary( All(for_statistics_cor) ~   Mean + Median+ SD+ Min + Max, data = for_statistics) 

# --- то же самое для компаний, не выигравших закупку: ---- 
# Объединяем данные по ИНН поставщика
all_company_no_procurement <- all_company_2024 %>%
  anti_join(procurement_merged, by = c("inn" = "supplier_inn"))

# Создаем переменную is_small
all_company_no_procurement <- all_company_no_procurement %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0)))
gg_miss_var(all_company_no_procurement)

for_statistics_no_proc <- dplyr::select(all_company_no_procurement, 
                                        c(
                                          'years_of_life', 
                                          'employers_number',
                                          'revenue', 'fixed_assets','profit_from_sales',
                                          # 'ROA', 
                                          'is_small'))

for_statistics_no_proc <- na.omit(for_statistics_no_proc)

corrplot(cor(for_statistics_no_proc))

# Корреляционная матрица
tab_corr(for_statistics_no_proc, wrap.labels = 10,
         CSS = list(
           css.thead = " font-style:italic; font-weight:normal; border-top:double black;
border-bottom:1px solid black; padding:0.2cm; ",
           css.firsttablecol = "font-style:italic; text-align:center; padding:0.1cm; "))

#табличка описательных статистик
datasummary( All(for_statistics_no_proc) ~   Mean + Median+ SD+ Min + Max, data = for_statistics_no_proc) 

# Графики по закупкам -----------------------------------------------------------------
str(procurement_company)
# сейчас year - это 2024, если есть данные по компании победителю в спарк и НА, если нет, 
# берем данные по компаниям, ктоорые выигрывали закупки (не только мебельные)
data_proc_2024 <- data_procure %>%
  filter(year == 2024) 

# Объединяем данные по ИНН поставщика
procurement_company_h1 <- procurement_merged %>%
  left_join(data_proc_2024, by = c("supplier_inn" = "inn")) %>%
  mutate(year = year(contract_date))%>%
  filter(year %in% 2020:2023)

# Создаем переменную is_small
procurement_company_h1 <- procurement_company_h1 %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0)))

# заменяем на год закупки
for_graph <- procurement_company_h1 %>%
  select(object_q, contract_price, is_small, year) %>%
  na.omit()

# Суммарный объем закупок мебели у малого бизнеса за 2020-2023
plot1 <- for_graph %>%
  filter(is_small == 1) %>%
  group_by(year) %>%
  summarise(total_volume = sum(contract_price, na.rm = TRUE)) %>%
  ggplot(aes(x = factor(year), y = total_volume)) +
  geom_col(fill = "steelblue") +
  labs(title = "Суммарный объем закупок химических веществ у малого бизнеса",
       x = "Год", y = "Объем закупок, руб") +
  theme_minimal() +
  scale_y_continuous(labels = scales::comma)  

print(plot1)

# Суммарный объем закупок мебели у всего бизнеса за 2020-2023
plot2 <- for_graph %>%
  group_by(year) %>%
  summarise(total_volume = sum(contract_price, na.rm = TRUE)) %>%
  ggplot(aes(x = factor(year), y = total_volume)) +
  geom_col(fill = "darkblue") +
  labs(title = "Суммарный объем закупок химических веществ у всего бизнеса",
       x = "Год", y = "Объем закупок, руб") +
  theme_minimal() + scale_y_continuous(labels = scales::comma) 
print(plot2) 

# Суммарный объем закупок мебели у крупного и среднего бизнеса за 2020-2023
plot3 <- for_graph %>%
  filter(is_small == 0) %>%
  group_by(year) %>%
  summarise(total_volume = sum(contract_price, na.rm = TRUE)) %>%
  ggplot(aes(x = factor(year), y = total_volume)) +
  geom_col(fill = "darkblue") +
  labs(title = "Суммарный объем закупок химических веществ у среднего и крупного бизнеса",
       x = "Год", y = "Объем закупок, руб") +
  theme_minimal() +
  scale_y_continuous(labels = scales::comma)  
print(plot3)

# Количество победителей закупок в разрезе размера компаний по годам
plot4 <- for_graph %>%
  mutate(company_size = ifelse(is_small == 1, "Малые", "Средние и Крупные")) %>%
  count(year, company_size) %>%
  ggplot(aes(x = factor(year), y = n, fill = company_size)) +
  geom_col(position = "dodge") + 
  scale_fill_manual(values = c("Средние и Крупные" = "darkblue", "Малые" = "steelblue")) +
  labs(title = "Количество побед в закупках химических веществ по размеру компаний",
       x = "Год", y = "Количество побед", fill = "Размер компании") +
  theme_minimal()
print(plot4)

# Объем закупок в разрезе размера компаний по годам
plot5 <- for_graph %>%
  mutate(company_size = ifelse(is_small == 1, "Малые", "Средние и Крупные")) %>%
  group_by(year, company_size) %>%
  summarise(total_volume = sum(contract_price, na.rm = TRUE)) %>%
  ggplot(aes(x = factor(year), y = total_volume, fill = company_size)) +
  geom_col(position = "dodge") + 
  scale_fill_manual(values = c("Средние и Крупные" = "darkblue", "Малые" = "steelblue")) +
  labs(title = "Объем закупок химических веществ по размеру компаний",
       x = "Год", y = "Объем закупок", fill = "Размер компании") +
  theme_minimal() +
  scale_y_continuous(labels = scales::comma)
print(plot5)

# график распределения закупок по году на примере 2023 года

plot6 <- procurement_merged %>%
  filter(year(contract_date) == 2023) %>%
  count(contract_date) %>%
  ggplot(aes(x = contract_date, y = n)) +
  geom_col(fill = "darkblue") +
  scale_x_date(date_breaks = "1 month", date_labels = "%b %Y") +
  labs(title = "Распределение закупок по дням в 2023 году",
       x = "Месяц", y = "Количество закупок") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_y_continuous(labels = scales::comma)
print(plot6)

# Ящики с усами по переменным и выбросы ----------
p1 <- ggplot(for_graph, aes(x = "", y = contract_price)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Цена контракта", y = "Цена (руб)", x = "") +
  theme_minimal()

print(p1)

boxplot(for_graph$contract_price,
        main = "Распределение цены контракта",
        ylab = "Цена контракта",
        xlab = "",
        col = "steelblue",
        border = "darkblue")

# Ящик с усами для object_q  
p2 <- ggplot(for_graph, aes(x = "", y = object_q)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Количество объектов", y = "Количество", x = "") +
  theme_minimal()
print(p2)


# for_graph - датасет только по закупкам, создаем for_graph_comp - только по компаниям
for_graph_comp <- all_company %>%
  select(employers_number,
         revenue, fixed_assets,profit_from_sales, year) %>% na.omit()

ggplot(for_graph_comp, aes(x = "", y = revenue)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Выручка", y = "Количество", x = "") +
  theme_minimal()

ggplot(for_graph_comp, aes(x = "", y = fixed_assets)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Основные средства", y = "Количество", x = "") +
  theme_minimal()

ggplot(for_graph_comp, aes(x = "", y = profit_from_sales)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Прибыль от продаж", y = "Количество", x = "") +
  theme_minimal()

ggplot(for_graph_comp, aes(x = "", y = employers_number)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Количество сотрудников", y = "Количество", x = "") +
  theme_minimal()

# Данные для Гипотезы 2: есть ли эффект реформы на вероятность победы в закупке? -------------
# собираем датасет
# год не имеет значения, по всем компаниям есть 5 лет (где-то просто НА),а нам нужен только размер
# берем данные по компаниям, ктоорые выигрывали закупки (не только химия)
data_proc_2024 <- data_procure %>%
  filter(year == 2024) 

# Объединяем данные по ИНН поставщика
procurement_company_h1 <- procurement_merged %>%
  left_join(data_proc_2024, by = c("supplier_inn" = "inn")) %>%
  mutate(year = year(contract_date))%>%
  filter(year %in% 2020:2023)

# Создаем переменную is_small
procurement_company_h1 <- procurement_company_h1 %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0)))


# Создаем переменные для логита и разрывной регрессии
procurement_company_rdd <- procurement_company_h1 %>%
  mutate(
    time_from_reform = as.numeric(contract_date - as.Date("2022-01-01")),
    post_2022 = ifelse(time_from_reform >= 0, 1, ifelse(is.na(contract_date), NA, 0)),
    contract_price_log = log(contract_price + 1),
    procurement_type_f = as.factor(procurement_type),
    region_f = as.factor(region))

sum(is.na(procurement_company_h1$is_small))
# пропусков х до и 33733 после выгрузки спарка по списку инн из контрактов

# Функция для удаления выбросов по IQR
remove_outliers_iqr <- function(data, column, multiplier) {
  q <- quantile(data[[column]], c(0.25, 0.75), na.rm = TRUE)
  iqr <- q[2] - q[1]
  lower <- q[1] - multiplier * iqr
  upper <- q[2] + multiplier * iqr
  data[data[[column]] >= lower & data[[column]] <= upper, ]
}

# Применяем очистку последовательно
procurement_clean <- procurement_company_rdd

# Очистка по contract_price_log
procurement_clean <- remove_outliers_iqr(procurement_clean, "contract_price_log", multiplier = 1.5)

# Очистка по object_q - игнорируем из-за специфики закупок + иначе удаляем слишком много

procurement_company_rdd <- procurement_clean 

# Сам логит ---------------------------------------------------------------

# str(procurement_company_rdd)
# не добавляю фиксированные эффекты года из-за мультиколл с пост_2022

logit_model_contract <- glm(is_small ~ post_2022 + object_q + contract_price_log + 
                              procurement_type_f,
                            family = binomial(link = "logit"),
                            data = procurement_company_rdd)
summary(logit_model_contract)
# Красивый вывод логит модели
stargazer(logit_model_contract, 
          type = "html",
          title = "Логит модель: Вероятность победы малого предприятия",
          dep.var.labels = "Победа малого предприятия (is_small = 1)",
          covariate.labels = c("После 2022 года", 
                               "Количество объектов в закупке",
                               "Лог цены контракта"),
          omit = c("procurement_type_f"),
          omit.labels = c("Способ определения поставщика (дамми)"),
          notes = "Контроль: тип закупки")

stargazer(logit_model_contract, 
          type = "text")

# Разрывная регрессия ----
# используем её, так как из-за мильтуколлинеарности с пост_2022 не можем добавить дамми года, 
# которые должны включат в себя другие изменения в экономике, 
# которые могли повлиять на вероятность победы МБ

str(procurement_company_rdd)
# Автоматический выбор ширины окна
bw_selector <- rdbwselect(y = procurement_company_rdd$is_small,
                          x = procurement_company_rdd$time_from_reform,
                          c = 0)
print(bw_selector)
summary(bw_selector)
bw_selector$bws[1]
# Разрывная регрессия с оптимальным окном и контролями
# не беру регион, потому что это регион компании, а не закупки + по нему НА)
rd_model1 <- rdrobust(y = procurement_company_rdd$is_small,
                      x = procurement_company_rdd$time_from_reform,
                      c = 0,
                      covs = cbind(procurement_company_rdd$object_q,
                                   procurement_company_rdd$contract_price_log,
                                   # as.numeric(procurement_company_rdd$region_f),
                                   as.numeric(procurement_company_rdd$procurement_type_f)
                      ),
                      h = bw_selector$bws[1])  # используем оптимальную ширину

summary(rd_model1)


rdplot(y = procurement_company_rdd$is_small,
       x = procurement_company_rdd$time_from_reform,
       c = 0,
       title = "Эффект реформы на вероятность закупок у малого бизнеса",
       x.label = "Время от повышения нормы закупок у СМП (дни)",
       y.label = "Вероятность закупок у СМП",
       col.dots = "steelblue",
       col.lines = "darkred")

# Разрывная регрессия с окном ±1 год
rd_model_1year <- rdrobust(y = procurement_company_rdd$is_small,
                           x = procurement_company_rdd$time_from_reform,
                           c = 0,
                           covs = cbind(procurement_company_rdd$object_q,
                                        procurement_company_rdd$contract_price_log,
                                        # as.numeric(procurement_company_rdd$region_f),
                                        as.numeric(procurement_company_rdd$procurement_type_f)),
                           h = 365) 

summary(rd_model_1year)

# проверка робастности
# Половина оптимального окна
rdd_half <- rdrobust(y = procurement_company_rdd$is_small,
                     x = procurement_company_rdd$time_from_reform,
                     c = 0,
                     covs = cbind(procurement_company_rdd$object_q,
                                  procurement_company_rdd$contract_price_log,
                                  # as.numeric(procurement_company_rdd$region_f),
                                  as.numeric(procurement_company_rdd$procurement_type_f)),
                     h = (bw_selector$bws[1] * 0.5))
summary(rdd_half)

# Двойное окно
rdd_double <- rdrobust(y = procurement_company_rdd$is_small,
                       x = procurement_company_rdd$time_from_reform,
                       c = 0,
                       h = bw_selector$bws[1] * 2)
summary(rdd_double)

# проверка с разными ядрами
rd_model_uniform <- rdrobust(y = procurement_company_rdd$is_small,
                             x = procurement_company_rdd$time_from_reform,
                             c = 0,
                             covs = cbind(procurement_company_rdd$object_q,
                                          procurement_company_rdd$contract_price_log,
                                          # as.numeric(procurement_company_rdd$region_f),
                                          as.numeric(procurement_company_rdd$procurement_type_f)),
                             h = bw_selector$bws[1],
                             kernel = "uniform")

rd_model_epanechnikov <- rdrobust(y = procurement_company_rdd$is_small,
                                  x = procurement_company_rdd$time_from_reform, 
                                  c = 0,
                                  h = bw_selector$bws[1],
                                  kernel = "epanechnikov")

# Список моделей
models <- list(
  "Оптимальное окно" = rd_model1,
  "Половина оптимального окна" = rdd_half,
  "Удвоенное оптимальное окно" = rdd_double,
  # "Окно ±1 год" = rd_model_1year,
  "Равномерное ядро" = rd_model_uniform,
  "Ядро Епанечникова" = rd_model_epanechnikov
)

# Вывод результатов в таблицу
results <- data.frame(
  Модель = names(models),
  Эффект = sapply(models, function(m) round(m$coef[1], 4)),
  P_значение = sapply(models, function(m) round(m$pv[1], 4)),
  Наблюдения = sapply(models, function(m) paste0(m$N_h[1], "/", m$N_h[2]))
)

# Добавляем звездочки значимости
results$Значимость <- sapply(results$P_значение, function(p) {
  ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.1, "*", "")))
})

print(results)

# Плацебо
rd_model_pl180 <- rdrobust(y = procurement_company_rdd$is_small,
                           x = procurement_company_rdd$time_from_reform,
                           c = 180,
                           covs = cbind(procurement_company_rdd$object_q,
                                        procurement_company_rdd$contract_price_log,
                                        # as.numeric(procurement_company_rdd$region_f),
                                        as.numeric(procurement_company_rdd$procurement_type_f)
                           ),
                           h = bw_selector$bws[1]) 

rd_model_pl_180 <- rdrobust(y = procurement_company_rdd$is_small,
                            x = procurement_company_rdd$time_from_reform,
                            c = -180,
                            covs = cbind(procurement_company_rdd$object_q,
                                         procurement_company_rdd$contract_price_log,
                                         # as.numeric(procurement_company_rdd$region_f),
                                         as.numeric(procurement_company_rdd$procurement_type_f)
                            ),
                            h = bw_selector$bws[1]) 

rd_model_pl90 <- rdrobust(y = procurement_company_rdd$is_small,
                          x = procurement_company_rdd$time_from_reform,
                          c = 90,
                          covs = cbind(procurement_company_rdd$object_q,
                                       procurement_company_rdd$contract_price_log,
                                       # as.numeric(procurement_company_rdd$region_f),
                                       as.numeric(procurement_company_rdd$procurement_type_f)
                          ),
                          h = bw_selector$bws[1]) 

rd_model_pl_90 <- rdrobust(y = procurement_company_rdd$is_small,
                           x = procurement_company_rdd$time_from_reform,
                           c = -90,
                           covs = cbind(procurement_company_rdd$object_q,
                                        procurement_company_rdd$contract_price_log,
                                        # as.numeric(procurement_company_rdd$region_f),
                                        as.numeric(procurement_company_rdd$procurement_type_f)
                           ),
                           h = bw_selector$bws[1])

models_pl <- list(
  "+ 180" = rd_model_pl180,
  "- 180" = rd_model_pl_180,
  "+ 90" = rd_model_pl90,
  "- 90" = rd_model_pl_90
)

# Вывод результатов в таблицу
results_pl <- data.frame(
  Модель = names(models_pl),
  Эффект = sapply(models_pl, function(m) round(m$coef[1], 4)),
  P_значение = sapply(models_pl, function(m) round(m$pv[1], 4)),
  Наблюдения = sapply(models_pl, function(m) paste0(m$N_h[1], "/", m$N_h[2]))
)

# Добавляем звездочки значимости
results_pl$Значимость <- sapply(results_pl$P_значение, function(p) {
  ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.1, "*", "")))
})

print(results_pl)

# Данные Гипотеза 1: есть ли эффект от закупок на финансовые показатели к --------

# данные по контрактам: procurement_merged
# данные по компаниям по годам: all_company

# Компании производства И торговли химии!!

# Создаем датасет с фактами побед в госзакупках
procurement_wins <- procurement_merged %>%
  mutate(year_of_win = year(contract_date)) %>%
  filter(year_of_win %in% 2020:2023) %>%
  group_by(supplier_inn, year_of_win) %>%
  summarise(
    win_count = n(),  # количество побед в году
    total_contract_amount = sum(contract_price, na.rm = TRUE)  # общая сумма контрактов
  ) %>%
  ungroup() %>%
  mutate(has_win = 1)  # факт победы = 1


# описательные статистики:
datasummary( All(procurement_wins)  ~   Mean + Median+ SD+ Min + Max, data = procurement_wins) 

# теперь только с первым годом победы
procurement_wins <- procurement_merged %>%
  mutate(year_of_win = year(contract_date)) %>%
  filter(year_of_win %in% 2020:2023) %>%
  group_by(supplier_inn) %>%
  summarise(
    first_year_of_win = min(year_of_win, na.rm = TRUE),   # первый год победы
    win_count = n(),                                # общее количество побед за все годы
    total_contract_amount = sum(contract_price, na.rm = TRUE),  # общая сумма контрактов
    .groups = "drop"
  ) %>%
  mutate(has_win = 1)   # индикатор наличия побед
# str(all_company)
# str(procurement_wins)
sum(is.na(procurement_wins$supplier_inn))

all_company$year <- as.numeric(all_company$year)

class(all_company$inn)
class(procurement_wins$supplier_inn)

# Присоединяем к all_company
all_company_with_wins <- all_company %>%
  left_join(procurement_wins, by = c("inn" = "supplier_inn")) %>%
  # Заменяем NA на 0 где нет побед
  mutate(
    has_win = ifelse(is.na(has_win), 0, has_win),
    win_count = ifelse(is.na(win_count), 0, win_count),
    total_contract_amount = ifelse(is.na(total_contract_amount), 0, total_contract_amount)
  ) 

sum(is.na(all_company$inn))
sum(is.na(all_company_with_wins$inn))

str(all_company_with_wins)
mean(all_company_with_wins$has_win)

# компаний выигрывали в закупках 1120 или 222 химических компаний, 
# после добавления торговых компаний 2980 или 587 уникальных
all_company_with_wins %>%
  filter(has_win == 1) %>%
  distinct(inn) %>%
  nrow()


# статистики:
all_company_with_wins %>%
  group_by(industry) %>%
  summarise(
    n = n(),
    per_cent_of_winners = mean(has_win, na.rm = TRUE)*100,
    total_winners = sum(has_win, na.rm = TRUE),
    win_count = sum(win_count, na.rm = TRUE),
    mean_total_contract_amount = sum(total_contract_amount)
  )


all_company_with_wins <- all_company_with_wins %>%
  mutate(
    log_revenue = ifelse(revenue >=0, log(revenue + 1), NA),  # логарифм выручки
    log_employers = ifelse(employers_number >=0, log(employers_number + 1), NA), # логарифм количества сотрудников  
    log_fixed_assets = ifelse(fixed_assets >= 0, log(fixed_assets+1), NA)  # логарифм основных средств
  )


# Создаем Тритмент - 2022 год для Гипотезы 3 -----------------------------------------------------
# и отбираем только смп
all_company_with_wins <- all_company_with_wins %>%
  mutate(
    treatment = ifelse(has_win == 1, 1, 0),
    post = ifelse(year >= 2022, 1, 0),
    # для Diff-in-Diff
    did = treatment * post
  ) %>%
  mutate(
    is_small = ifelse(size %in% c("Малые предприятия", "Микропредприятия"), 1, 
                      ifelse(is.na(size), NA, 0))) %>% 
  filter(is_small == 1)


# Гипотеза 3: влияние реформы на компанию - заведомо ноль шансов на значимость --------
# all_company_with_wins - датасет где есть факт победы/нет компании в закупке, но без фильтра по году выигрыша (т.е. 2020 не убрала)

gg_miss_var(all_company_with_wins)

all_company_with_wins_clean <-  all_company_with_wins

all_company_with_wins_clean <- remove_outliers_iqr(all_company_with_wins_clean, "log_revenue", multiplier = 2)
all_company_with_wins_clean <- remove_outliers_iqr(all_company_with_wins_clean, "log_fixed_assets", multiplier = 2)
all_company_with_wins_clean <- remove_outliers_iqr(all_company_with_wins_clean, "profit_from_sales", multiplier = 5)

# функция очистки выбросов превращает те записи, в которых в переменной, по которой убираем выбросы, стоит НА, в сплошное НА
# поэтому убираем выбросы и чистим от на
all_company_with_wins_clean <- all_company_with_wins_clean %>%
  filter(!is.na(treatment))


all_company_with_wins_clean %>%
  filter(has_win == 1) %>%
  # distinct(inn) %>%
  nrow()
# с очисткой остается  579 наблюдения с победами в закупках по 145 компании
# после добавления компаний торголви 1241 наблюдения по 325 компаниям

# параллельность претрендов

# Проверка параллельных претрендов ДО 2022
pre_trend_data_2022 <- all_company_with_wins_clean %>%
  filter(year < 2022)  %>% # только годы до реформы
  select(year, log_revenue, treatment, profit_from_sales, log_fixed_assets)
# 3946 наблюдений, новое - 11267

# есть данные по 2020 и по 2021, их не равное кол-во (1228 и 1253), новое (5379, 5888)
# т.к. при очистке от выбросов также очистились НА)
table(pre_trend_data_2022$year)

# Претренды для выручки
pre_revenue_2022 <- lm(log_revenue ~ factor(year) * treatment, data = pre_trend_data_2022)
summary(pre_revenue_2022)

# Претренды для прибыли
pre_profit_2022 <- lm(profit_from_sales ~ factor(year) * treatment, data = pre_trend_data_2022)
summary(pre_profit_2022)

# Претренды для основных средств
pre_assets_2022 <- lm(log_fixed_assets ~ factor(year) * treatment, data = pre_trend_data_2022)
summary(pre_assets_2022)

pretrend_models <- list(pre_revenue_2022, pre_profit_2022, pre_assets_2022)
stargazer(pretrend_models, 
          type = "html",
          title = "Параллельность трендов до 2022 года",
          dep.var.labels = c("Log (Выручка)", "Прибыль", 
                             "Log (Основные средства)"),
          single.row = FALSE,
          no.space = TRUE,
          digits = 3)
# factor(year)2021:treatment незначим во всех моделях

# Претренды параллельны ура!!
pre_results <- data.frame(
  Переменная = c("Выручка", "Прибыль", "Основные средства"),
  P_Value_2021 = c(
    summary(pre_revenue_2022)$coefficients["factor(year)2021:treatment", 4],
    summary(pre_profit_2022)$coefficients["factor(year)2021:treatment", 4],
    summary(pre_assets_2022)$coefficients["factor(year)2021:treatment", 4]
  ))


print(pre_results)


# графики
# График 1: log_revenue
ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(log_revenue, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  labs(title = "Динамика log(Выручка)", x = "Год", y = "log(Выручка)", color = "Группа") +
  theme_minimal()
# с трендами
ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(log_revenue, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  # Добавляем линии тренда до и после 2022 года с доверительными интервалами
  geom_smooth(data = . %>% filter(year <= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  geom_smooth(data = . %>% filter(year >= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  labs(title = "Динамика log(Выручка)", x = "Год", y = "log(Выручка)", color = "Группа") +
  theme_minimal()

# График 2: profit_from_sales
ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(profit_from_sales, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  labs(title = "Динамика прибыли", x = "Год", y = "Прибыль", color = "Группа") +
  theme_minimal()

ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(profit_from_sales, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  # Добавляем линии тренда до и после 2022 года с доверительными интервалами
  geom_smooth(data = . %>% filter(year <= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  geom_smooth(data = . %>% filter(year >= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  labs(title = "Динамика прибыли", x = "Год", y = "Прибыль", color = "Группа") +
  scale_y_continuous(labels = scales::comma) +
  theme_minimal()

# График 3: log_fixed_assets
ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(log_fixed_assets, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  labs(title = "Динамика log(Основные средства)", x = "Год", y = "log(Основные средства)", color = "Группа") +
  theme_minimal()

ggplot(data = all_company_with_wins_clean %>% 
         group_by(year, treatment) %>% 
         summarise(mean_val = mean(log_fixed_assets, na.rm = TRUE), .groups = "drop"),
       aes(x = year, y = mean_val, 
           color = factor(treatment, labels = c("Контроль", "Лечение")), 
           group = treatment)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "black") +
  # Добавляем линии тренда до и после 2022 года с доверительными интервалами
  geom_smooth(data = . %>% filter(year <= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  geom_smooth(data = . %>% filter(year >= 2022), 
              method = "lm", se = TRUE, alpha = 0.2, size = 1.2, linetype = "dashed") +
  labs(title = "Динамика log(Основные средства)", x = "Год", y = "log(Основные средства)", color = "Группа") +
  theme_minimal()

# сама проверка Гипотезы 3 ----
did_models3 <- list()

# DiD для лог выручки
did_models3$revenue <- lm(log_revenue ~ did + post + treatment 
                          + log_employers + log_fixed_assets + profit_from_sales + years_of_life
                          + industry + region,
                          data = all_company_with_wins_clean)

# DiD для прибыли от продаж
did_models3$profit <- lm(profit_from_sales ~ did + post + treatment 
                         + log_revenue + log_employers + log_fixed_assets + years_of_life
                         + industry + region,
                         data = all_company_with_wins_clean)

# DiD для лог основных средств
did_models3$assets <- lm(log_fixed_assets ~ did + post + treatment 
                         + log_revenue + log_employers + profit_from_sales + years_of_life
                         + industry + region,
                         data = all_company_with_wins_clean)
vif(did_models3$revenue)
vif(did_models3$profit)
vif(did_models3$assets)
# мультиколлинеарности нет

modelsummary(did_models3, 
             title = "DiD Models",
             output =  "html",
             stars = TRUE,
             coef_omit = "^(industry|region)")

stargazer(did_models3, 
          type = "html",
          title = "Разность разностей: влияние реформы 2022 года",
          dep.var.labels = c("Log (Выручка)", "Прибыль", 
                             "Log (Основные средства)"),
          omit = c("region", "industry"),
          omit.labels = c("Регион (фикс. эффекты)", "Отрасль (фикс. эффекты)"),
          covariate.labels = c("После 2022 * Treatment",   # did
                               "После 2022",                       # post
                               "Treatment",                        # treatment
                               "Возраст компании",
                               "Log (Количество сотрудников)",    # log_employers
                               "Log (Выручка)",                    # log_revenue
                               "Прибыль",                          # profit_from_sales
                               "Log (Основные средства)"),         # log_fixed_assets
          order = c("did", "post", "treatment", "years_of_life","log_employers","log_revenue", 
                    "profit_from_sales", "log_fixed_assets"),
          single.row = FALSE,
          no.space = TRUE,
          digits = 3)


# Создаем Тритмент - выигрыш в закупке --------------------------------------------
all_company_with_wins_2 <- all_company_with_wins %>%
  mutate(
    treatment = ifelse(!is.na(first_year_of_win), 1, 0))

all_company_with_wins_2 %>%
  group_by(first_year_of_win) %>%
  summarise(n_companies = n_distinct(inn))


# убираем компании, где первый выигрыш в 2020, т.к. для них нет периода до
all_company_with_wins_filtered <- all_company_with_wins_2 %>%
  filter(is.na(first_year_of_win) | first_year_of_win != 2020)

# Гипотеза 1 ступнчатый диф и условная параллельность претрендов ---------------------------

# Проверка: после оценки модели смотрим summary
# summary(att_gt_results)treatment, post, did,
gg_miss_var(all_company_with_wins_2)

all_company_with_wins_filtered <- all_company_with_wins_2 %>%
  filter(is.na(first_year_of_win) | first_year_of_win != 2020) %>%
  mutate(
    inn = as.numeric(inn),
    first_year_of_win = ifelse(is.na(first_year_of_win), 0, first_year_of_win)) %>%
  select ( treatment, inn, first_year_of_win, year, log_revenue, log_employers, 
           log_fixed_assets,
           profit_from_sales, industry, region, years_of_life) %>% 
  na.omit()

all_company_with_wins_filtered %>%
  group_by(first_year_of_win) %>%
  summarise(n_companies = n_distinct(inn))

check <-  all_company_with_wins_filtered %>%
  filter(first_year_of_win > 0) %>%  # Только обработанные компании
  group_by(inn) %>%
  summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    first_year_of_win,
    years_before_treatment = first_year_of_win - min_year,
    has_pre_period = years_before_treatment > 0
  ) %>%
  ungroup()

# где-то у четверти нет предпериода, из-за удаления НА

# удаляем компании, для которых нет предпериода
companies_to_remove <- all_company_with_wins_filtered %>%
  filter(first_year_of_win > 0) %>%
  group_by(inn) %>%
  summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE), 
    years_before_treatment = first_year_of_win - min_year,
  ) %>%
  ungroup() %>%
  filter(years_before_treatment <= 0)%>%
  pull(inn)

all_company_with_wins_filtered <- all_company_with_wins_filtered %>%
  filter(!inn %in% companies_to_remove)

# достаточно ли наблюдений в каждой группе?
treatment_check <- all_company_with_wins_filtered %>%
  group_by(first_year_of_win, year) %>%
  summarise(
    n_treated = sum(treatment == 1, na.rm = TRUE),
    n_control = sum(treatment == 0, na.rm = TRUE),
    .groups = "drop"
  ) 

print(treatment_check, n = Inf) 

all_company_with_wins_filtered %>%
  group_by(first_year_of_win) %>%
  summarise(n_companies = n_distinct(inn))

# считаем саму оценку  
att_results_revenue <- att_gt(
  yname = "log_revenue",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = all_company_with_wins_filtered,
  xformla = ~ log_employers  + years_of_life, 
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn"
)

summary(att_results_revenue)

att_results_profit <- att_gt(
  yname = "profit_from_sales",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = all_company_with_wins_filtered,
  xformla = ~ log_employers  + years_of_life,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn"
)

summary(att_results_profit)

att_results_assets <- att_gt(
  yname = "log_fixed_assets",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = all_company_with_wins_filtered,
  xformla = ~ log_employers + years_of_life,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn"
)

summary(att_results_assets)



# Мэтчинг Гипотеза 1  -------------------------------------------------------

# Берем для каждой компании самый ранний год появления
matching_data_pre <- all_company_with_wins_filtered %>%
  group_by(inn) %>%
  # filter(year == min_year)  %>%
  # Находим самый ранний год для каждой компании
  mutate(min_year = min(year)) %>%
  # Берем данные только за самый ранний год
  filter(year == min_year) %>%
  ungroup() %>%
  select(treatment, inn, log_revenue, log_employers, 
         log_fixed_assets,
         profit_from_sales, industry, region, years_of_life, min_year)

table(matching_data_pre$min_year)

# PSM мэтчинг
matched_result <- matchit(
  treatment ~ log_revenue + log_employers + 
    log_fixed_assets +
    profit_from_sales + industry + region + years_of_life,
  data = matching_data_pre,
  method = "nearest",    
  distance = "glm",      
  ratio = 1,             
  replace = FALSE)

summary(matched_result)
# Получаем мэтченные компании
matched_companies <- match.data(matched_result)$inn
matching_data_pre_after <- matching_data_pre %>%
  filter(inn %in% matched_companies) %>%
  group_by(inn) %>%
  ungroup()

# Создаем полную панель мэтченных компаний для staggered DiD
matched_panel_data <- all_company_with_wins_filtered %>%
  filter(inn %in% matched_companies) %>%
  group_by(inn) %>%
  ungroup()

# Проверяем результаты
summary(matched_result)
table(matched_panel_data$treatment)

# Выводим красивую таблицу результатов мэтчинга


tab <- CreateTableOne(vars = c("log_revenue", "log_employers", 
                               "log_fixed_assets",
                               "profit_from_sales",  "years_of_life"),
                      strata = "treatment", 
                      data = matching_data_pre,
                      factorVars = c("industry", "region"),
                      test = TRUE)
tab
print(tab, smd = TRUE) 

tab_after <- CreateTableOne(vars = c("log_revenue", "log_employers", 
                                     "log_fixed_assets",
                                     "profit_from_sales",  "years_of_life"),
                            strata = "treatment", 
                            data = matching_data_pre_after,
                            factorVars = c("industry", "region"),
                            test = TRUE)
tab_after

# straggered DiD на мэтченных данных ----------------------------------------------------------

matched_panel_data <- matched_panel_data %>%
  mutate(inn = as.numeric(factor(inn)))


# достаточно ли наблюдений в каждой группе?
treatment_check <- matched_panel_data %>%
  group_by(first_year_of_win, year) %>%
  summarise(
    n_treated = sum(treatment == 1, na.rm = TRUE),
    n_control = sum(treatment == 0, na.rm = TRUE),
    .groups = "drop"
  ) 

print(treatment_check, n = Inf) 

matched_panel_data %>%
  group_by(first_year_of_win) %>%
  summarise(n_companies = n_distinct(inn))

# считаем саму оценку 
att_results_revenue <- att_gt(
  yname = "log_revenue",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = matched_panel_data,
  xformla = ~ log_employers  + years_of_life, 
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE 
)

summary(att_results_revenue)

att_results_profit <- att_gt(
  yname = "profit_from_sales",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = matched_panel_data,
  xformla = ~ log_employers  + years_of_life,
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE 
)

summary(att_results_profit)

att_results_assets <- att_gt(
  yname = "log_fixed_assets",
  tname = "year",
  idname = "inn",
  gname = "first_year_of_win",
  data = matched_panel_data,
  xformla = ~ log_employers + years_of_life,
  # + industry,
  est_method = "dr",
  control_group = "notyettreated",
  anticipation = 0,
  bstrap = TRUE,
  cband = TRUE,
  biters = 1000,
  clustervars = "inn",
  panel = FALSE 
)

summary(att_results_assets)


# Результаты в динамике
dynamic_effects_revenue <- aggte(att_results_revenue, type = "dynamic")
dynamic_effects_profit <- aggte(att_results_profit, type = "dynamic")
dynamic_effects_assets <- aggte(att_results_assets, type = "dynamic")


models_did <- list(
  "Log(Выручка)" = dynamic_effects_revenue ,
  "Прибыль" = dynamic_effects_profit,
  "Log(Основные средства)" = dynamic_effects_assets)

# Красивый вывод через modelsummary
modelsummary(
  models_did,
  stars = TRUE,  # Включаем звездочки
  title = "Ступенчатая разность разностей: влияние выигрыша контракта в динамике",
  gof_omit = "Std.Errors|by|ngroup|ntime|type"
)


# Результаты по группам

# Агрегируем результаты
overall_revenue <- aggte(att_results_revenue, type = "group")
overall_profit <- aggte(att_results_profit, type = "group") 
overall_assets <- aggte(att_results_assets, type = "group")

models_did2 <- list(
  "Log(Выручка)" = overall_revenue,
  "Прибыль" = overall_profit,
  "Log(Основные средства)" = overall_assets)

# Красивый вывод через modelsummary
modelsummary(
  models_did2,
  stars = TRUE,  # Включаем звездочки
  title = "Ступенчатая разность разностей: влияние выигрыша контракта по группам",
  gof_omit = "Std.Errors|by|ngroup|ntime|type"
)


# графики
ggdid(dynamic_effects_revenue, 
      title = "Эффект выигрышей на выручку") +
  theme_minimal() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "gray50") +
  labs(x = "Годы относительно первого выигрыша", y = "Эффект на Log(Выручка)")

ggdid(dynamic_effects_profit, 
      title = "Эффект выигрышей на прибыль") +
  theme_minimal() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "gray50") +
  labs(x = "Годы относительно первого выигрыша", y = "Эффект на Прибыль") +
  scale_y_continuous(labels = scales::comma) 

ggdid(dynamic_effects_assets, 
      title = "Эффект выигрышей на основные средства") +
  theme_minimal() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "gray50") +
  labs(x = "Годы относительно первого выигрыша", y = "Эффект на Log(Основные средства)")
