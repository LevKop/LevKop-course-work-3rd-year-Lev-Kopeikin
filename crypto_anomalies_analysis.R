# КУРСОВАЯ РАБОТА. ЭМПИРИЧЕСКИЙ АНАЛИЗ ПОВЕДЕНЧЕСКИХ АНОМАЛИЙ НА РЫНКЕ КРИПТОВАЛЮТ

#### 0.УСТАНОВКА И ПОДКЛЮЧЕНИЕ ПАКЕТОВ ####

install.packages(c("quantmod", "xts", "zoo", "PerformanceAnalytics","rugarch", "sandwich", "lmtest", "dplyr", "tidyr", "grid",  "ggplot2", "gridExtra", "scales"))

library(quantmod)             # загрузка котировок с Yahoo Finance
library(xts)                  # формат временных рядов
library(zoo)                  # утилиты для xts (na.locf, rollapply и т. д.)
library(PerformanceAnalytics) # финансовые метрики, скошенность, эксцесс
library(rugarch)              # оценка GARCH-моделей
library(sandwich)             # робастные ковариационные матрицы (Newey-West)
library(lmtest)               # coeftest, waldtest с робастными стандартными ошибками
library(dplyr)                # манипуляции с таблицами
library(tidyr)                # преобразования long/wide
library(ggplot2)              # визуализация
library(gridExtra)            # вывод нескольких графиков на одном экране
library(grid)                 # для таблиц
library(scales)               # форматирование осей

# Единый стиль для всех графиков, чтобы не настраивать его заново каждый раз.
theme_set(
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 13),
      plot.subtitle = element_text(size = 10, color = "grey30"),
      strip.text = element_text(face = "bold")
    )
)


Sys.setlocale("LC_TIME", "C")

set.seed(2026)


#### 1. ЗАГРУЗКА ИСТОРИЧЕСКИХ КОТИРОВОК ####
# Yahoo Finance отдаёт данные через пакет quantmod функцией getSymbols(). По итогам запроса в текущее окружение R создаётся xts-объект с именем тикера. В нём шесть столбцов: Open, High, Low, Close, Volume, Adjusted.Для нашей задачи достаточно столбца Close (цена закрытия).

tickers     <- c("BTC-USD", "ETH-USD", "BNB-USD", "XRP-USD", "SOL-USD")
short_names <- c("BTC", "ETH", "BNB", "XRP", "SOL")

start_date <- as.Date("2022-01-01")
end_date   <- as.Date("2025-12-31")

# Загружаем котировки в цикле. auto.assign = TRUE создаёт переменные с именами тикеров в глобальном окружении. 

for (tk in tickers) {
  getSymbols(tk, src = "yahoo", from = start_date, to = end_date,
             auto.assign = TRUE)
}

# Собираем цены закрытия в один xts. Cl() из quantmod достаёт столбец Close.
prices_list <- lapply(tickers, function(tk) Cl(get(tk)))
prices <- do.call(merge, prices_list)
colnames(prices) <- short_names

# Диагностика. Если какие-то монеты пришли с большим количеством пропусков в начале, дальше это будет видно.
cat("Размер таблицы цен:", nrow(prices), "x", ncol(prices), "\n")
cat("Период:", as.character(min(index(prices))), "—",
    as.character(max(index(prices))), "\n\n")
cat("Количество непропущенных наблюдений по монетам:\n")
print(colSums(!is.na(prices)))
cat("\nКоличество пропусков по монетам:\n")
print(colSums(is.na(prices)))

# Заполнение редких пропусков последним известным значением.
prices <- na.locf(prices, na.rm = FALSE)
prices <- na.omit(prices)



#### 2. ЛОГАРИФМИЧЕСКИЕ ДОХОДНОСТИ ####

# Используется для регрессий (H2) и для расчёта простых доходностей, которые нужны для (H1).

log_returns <- diff(log(prices))
log_returns <- na.omit(log_returns)  # первое значение — NA, его убираем

cat("Размер таблицы доходностей:", nrow(log_returns), "x",
    ncol(log_returns), "\n\n")



#### 3. ОПИСАТЕЛЬНАЯ СТАТИСТИКА ####


##### 3.1. Таблица описательной статистики #####

desc_stat <- function(x) {
  c(N        = length(x),
    Mean     = mean(x),
    Median   = median(x),
    SD       = sd(x),
    Min      = min(x),
    Max      = max(x),
    Skewness = PerformanceAnalytics::skewness(x),
    Excess_Kurtosis = PerformanceAnalytics::kurtosis(x))
}

desc_table <- t(sapply(short_names,
                       function(nm) desc_stat(coredata(log_returns[, nm]))))
desc_table <- round(desc_table, 4)
cat("=== Описательная статистика дневных лог-доходностей ===\n")
print(desc_table)

desc_table_plot <- tableGrob(
  as.data.frame(desc_table),
  rows = rownames(desc_table),
  theme = ttheme_minimal(
    core = list(
      
      fg_params = list(fontsize = 10)
      
    ),
    rowhead = list(
      fg_params = list(fontsize = 10, fontface = "bold")
      
    ),
    colhead = list(
      fg_params = list(fontsize = 11, fontface = "bold")
    )
  )
)
grid.newpage()
grid.text(
  
  "Описательная статистика дневных логарифмических доходностей",
  y = 0.93,
  gp = gpar(fontsize = 14, fontface = "bold")
)
pushViewport(viewport(y = 0.45, height = 0.78))
grid.draw(desc_table_plot)
popViewport()


##### 3.2. График динамики цен ####
prices_df <- data.frame(Date = index(prices), coredata(prices))
prices_long <- prices_df %>%
  pivot_longer(-Date, names_to = "Coin", values_to = "Price") %>%
  mutate(Coin = factor(Coin, levels = short_names))

p_prices <- ggplot(prices_long, aes(x = Date, y = Price, color = Coin)) +
  geom_line(linewidth = 0.6) +
  facet_wrap(~ Coin, scales = "free_y", ncol = 2) +
  scale_y_continuous(labels = label_dollar()) +
  geom_vline(xintercept = as.numeric(as.Date("2022-11-11")),
             linetype = "dotted", color = "grey40") +
  geom_vline(xintercept = as.numeric(as.Date("2024-01-11")),
             linetype = "dashed", color = "grey20") +
  labs(title = "Динамика цен пяти криптовалют, 2022–2025",
       subtitle = paste("Пунктир: 11.11.2022 (крах FTX);",
                        "штрих: 11.01.2024 (запуск спотовых ETF на BTC)"),
       x = NULL, y = "Цена закрытия, USD") +
  theme(legend.position = "none")
print(p_prices)

##### 3.3. График дневных лог-доходностей ####
returns_df <- data.frame(Date = index(log_returns), coredata(log_returns))
returns_long <- returns_df %>%
  pivot_longer(-Date, names_to = "Coin", values_to = "LogReturn") %>%
  mutate(Coin = factor(Coin, levels = short_names))

p_returns <- ggplot(returns_long, aes(x = Date, y = LogReturn, color = Coin)) +
  geom_line(alpha = 0.7, linewidth = 0.3) +
  facet_wrap(~ Coin, ncol = 2) +
  labs(title = "Дневные логарифмические доходности",
       x = NULL, y = "ln(P_t / P_{t-1})") +
  theme(legend.position = "none")
print(p_returns)

##### 3.4. Гистограммы доходностей. ####

p_hist <- ggplot(returns_long, aes(x = LogReturn)) +
  geom_histogram(aes(y = after_stat(density)), bins = 60,
                 fill = "steelblue", alpha = 0.75) +
  stat_function(fun = dnorm,
                args = list(mean = 0, sd = 0.04),
                color = "red", linewidth = 0.7) +
  facet_wrap(~ Coin, scales = "free", ncol = 2) +
  labs(title = "Распределение логарифмических доходностей",
       subtitle = "Красная линия — нормальное распределение N(0; 0.04^2) для сравнения",
       x = "Логарифмическая доходность", y = "Плотность")
print(p_hist)

##### 3.5. Корреляционная матрица. ####

cor_matrix <- cor(coredata(log_returns))
cat("\n=== Корреляционная матрица дневных доходностей ===\n")
print(round(cor_matrix, 3))

# Превращаем корреляционную матрицу в таблицу
cor_df <- as.data.frame(as.table(cor_matrix))

colnames(cor_df) <- c("Coin1", "Coin2", "Correlation")

# График корреляционной матрицы
p_cor <- ggplot(cor_df, aes(x = Coin1, y = Coin2, fill = Correlation)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = round(Correlation, 3)), size = 4) +
  scale_fill_gradient2(
    low = "#B2182B",
    mid = "white",
    high = "#1B7837",
    midpoint = 0,
    limits = c(-1, 1),
    name = "Корреляция"
  ) +
  labs(
    title = "Корреляционная матрица дневных логарифмических доходностей",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_cor)



#### 4. ГИПОТЕЗА ####

##### 1. ЭФФЕКТ МОМЕНТУМА ####


# 4.1. Простые недельные доходности
# Для портфельных тестов нужны простые доходности (а не логарифмические)
simple_daily <- exp(log_returns) - 1

# Агрегация к неделе. Для простых доходностей формула сложного процента:

weekly_simple <- apply.weekly(
  simple_daily,
  function(x) apply(x + 1, 2, prod) - 1
)
cat("Размер таблицы недельных доходностей:", nrow(weekly_simple), "x",
    ncol(weekly_simple), "\n")


# 4.2. Функция, реализующая стратегию J/K
# На каждой точке ребалансировки 5 монет ранжируются по совокупной доходности за J прошедших недель. Двое лучших идут в long, двое худших в short, средняя одна — пропускается.
 
momentum_strategy <- function(weekly_returns, J, K) {
  n_weeks <- nrow(weekly_returns)
  n_coins <- ncol(weekly_returns)

  cum_J <- rollapplyr(
    weekly_returns + 1, width = J,
    FUN = function(x) apply(x, 2, prod) - 1,
    by.column = FALSE, fill = NA
  )

  port_returns <- xts(rep(NA_real_, n_weeks),
                      order.by = index(weekly_returns))

  reb_points <- seq(from = J, to = n_weeks - K, by = K)

  for (t in reb_points) {
    # Ранжируем монеты по их совокупной доходности за J прошлых недель.
    # Ранг 1 — самая низкая доходность, ранг 5 — самая высокая.
    past <- as.numeric(cum_J[t, ])
    ranks <- rank(past, ties.method = "first")

    winners <- which(ranks >= 4)  # две лучшие монеты (ранги 4 и 5)
    losers  <- which(ranks <= 2)  # две худшие (ранги 1 и 2)

    # Доходности на горизонте удержания
    future <- weekly_returns[(t + 1):(t + K), , drop = FALSE]

    # На каждой неделе удержания: средняя простая доходность 2 победителей минус средняя 2 проигравших. Это и есть «long winners − short losers».
    weekly_spread <- rowMeans(future[, winners, drop = FALSE]) -
                     rowMeans(future[, losers,  drop = FALSE])

    port_returns[(t + 1):(t + K)] <- weekly_spread
  }

  port_returns <- na.omit(port_returns)

  list(returns = port_returns,
       mean    = mean(port_returns),
       sd      = sd(port_returns),
       n       = length(port_returns))
}

# 4.3. Прогон по сетке 4×4 с тестом Newey-West
J_grid <- c(1, 2, 4, 8)
K_grid <- c(1, 2, 4, 8)

results_jk <- expand.grid(J = J_grid, K = K_grid)
results_jk$Mean   <- NA_real_
results_jk$tstat  <- NA_real_
results_jk$pvalue <- NA_real_
results_jk$N      <- NA_integer_

# Сохраняем сами стратегии, чтобы потом достать лучшую.
strategies <- list()

for (i in seq_len(nrow(results_jk))) {
  J_i <- results_jk$J[i]
  K_i <- results_jk$K[i]

  strat <- momentum_strategy(weekly_simple, J = J_i, K = K_i)
  strategies[[paste0("J", J_i, "K", K_i)]] <- strat

  # Newey-West t-тест: регрессия r_t = c + e_t, стандартная ошибка с поправкой на автокорреляцию и гетероскедастичность.
  fit <- lm(coredata(strat$returns) ~ 1)
  nw_vcov <- NeweyWest(fit, prewhite = FALSE)
  nw_se   <- sqrt(diag(nw_vcov))[1]
  tval    <- coef(fit)[1] / nw_se

  # Односторонний тест H1: μ > 0.
  pval_one_sided <- 1 - pt(tval, df = length(strat$returns) - 1)

  results_jk$Mean[i]   <- strat$mean
  results_jk$tstat[i]  <- tval
  results_jk$pvalue[i] <- pval_one_sided
  results_jk$N[i]      <- strat$n
}

# вывод
results_jk$Mean_pct <- round(100 * results_jk$Mean, 3)
results_jk$tstat   <- round(results_jk$tstat, 3)
results_jk$pvalue  <- round(results_jk$pvalue, 3)
results_jk$Sign    <- ifelse(results_jk$pvalue < 0.01, "***",
                       ifelse(results_jk$pvalue < 0.05, "**",
                       ifelse(results_jk$pvalue < 0.10, "*", "")))

cat("\n=== Результаты по сетке J × K ===\n")
print(results_jk[, c("J", "K", "Mean_pct", "tstat", "pvalue", "Sign", "N")])


# Таблица результатов J × K в панели Plots

jk_table <- results_jk[, c("J", "K", "Mean_pct", "tstat", "pvalue", "Sign", "N")]
jk_table_plot <- tableGrob(
  jk_table,
  rows = NULL,
  theme = ttheme_minimal(
    core = list(
      fg_params = list(fontsize = 10)
    ),
    colhead = list(
      fg_params = list(fontsize = 11, fontface = "bold")
    )
  )
)
grid.newpage()
grid.text(
  
  "Результаты проверки моментум-стратегии по сетке J × K",
  
  y = 0.94,
  gp = gpar(fontsize = 14, fontface = "bold")
)
pushViewport(viewport(y = 0.45, height = 0.80))
grid.draw(jk_table_plot)
popViewport()

# 4.4. Тепловая карта 4×4
p_heat <- ggplot(results_jk,
                 aes(x = factor(K), y = factor(J), fill = Mean_pct)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = paste0(Mean_pct, "%\nt=", tstat, " ", Sign)),
            size = 3.2) +
  scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#1B7837",
                       midpoint = 0,
                       name = "Средняя\nнедельная\nдоходность, %") +
  labs(title = "Гипотеза 1. Эффект моментума: стратегия long winners − short losers",
       subtitle = "Сетка J (формирование) × K (удержание) недель.  Звёздочки — значимость: *** p<0.01, ** p<0.05, * p<0.1",
       x = "K — горизонт удержания, недели",
       y = "J — горизонт формирования, недели")
print(p_heat)

# 4.5. Лучшая стратегия и проверка на рыночный фактор
# Из всех 16 комбинаций берём ту, где t-статистика максимальна.
best_idx <- which.max(results_jk$tstat)
J_best <- results_jk$J[best_idx]
K_best <- results_jk$K[best_idx]
cat("\nЛучшая по t-статистике стратегия: J =", J_best, ", K =", K_best, "\n")

best_strat <- strategies[[paste0("J", J_best, "K", K_best)]]

# Рыночный портфель: равновзвешенный индекс пяти монет.
# Простая доходность индекса = среднее арифметическое простых доходностей.
weekly_market <- xts(rowMeans(weekly_simple),
                     order.by = index(weekly_simple))

# Сопоставляем по датам (стратегия начинается позже из-за J недель прогрева)
common_dates <- index(best_strat$returns)
df_factor <- data.frame(
  Date = common_dates,
  mom  = as.numeric(best_strat$returns),
  mkt  = as.numeric(weekly_market[common_dates])
)


fit_factor <- lm(mom ~ mkt, data = df_factor)
nw_factor  <- coeftest(fit_factor,
                       vcov = NeweyWest(fit_factor, prewhite = FALSE))
cat("\n=== Регрессия моментум-доходности на рыночный фактор ===\n")
print(nw_factor)



# 4.6. Накопленная доходность стратегии и рынка
df_factor$cum_mom <- cumprod(1 + df_factor$mom)
df_factor$cum_mkt <- cumprod(1 + df_factor$mkt)

cum_long <- df_factor %>%
  select(Date, `Стратегия моментума` = cum_mom,
         `Равновзвешенный рынок` = cum_mkt) %>%
  pivot_longer(-Date, names_to = "Серия", values_to = "Стоимость")

p_cum <- ggplot(cum_long, aes(x = Date, y = Стоимость, color = Серия)) +
  geom_line(linewidth = 0.9) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "grey50") +
  scale_color_manual(values = c("Стратегия моментума" = "#1B7837",
                                "Равновзвешенный рынок" = "#2C7FB8")) +
  labs(title = paste0("Накопленная стоимость 1 USD: моментум J=",
                      J_best, " / K=", K_best, " против рынка"),
       x = NULL, y = "Накопленная стоимость, USD") +
  theme(legend.position = "bottom", legend.title = element_blank())
print(p_cum)



##### 2. ЭФФЕКТ ПОНЕДЕЛЬНИКА #####


# 5.1. Подготовка таблицы с днями недели
returns_df <- data.frame(Date = index(log_returns), coredata(log_returns))
returns_df$weekday <- weekdays(returns_df$Date)

# Фиксируем порядок: понедельник на первом месте — чтобы он стал базовой категорией в регрессии 
returns_df$weekday <- factor(
  returns_df$weekday,
  levels = c("Monday", "Tuesday", "Wednesday", "Thursday",
             "Friday", "Saturday", "Sunday")
)

# 5.2. OLS-регрессия для каждой монеты + F-тест совместной значимости фиктивных переменных
dow_results <- list()

for (coin in short_names) {
  # Длинная модель: с дамми-переменными
  full_model <- lm(returns_df[[coin]] ~ weekday, data = returns_df)
  # Короткая модель: только константа
  null_model <- lm(returns_df[[coin]] ~ 1, data = returns_df)

  # Newey-West коэффициенты
  nw_coef <- coeftest(full_model,
                      vcov = NeweyWest(full_model, prewhite = FALSE))

  # F-тест с робастной ковариацией: длинная против короткой.

  Ftest <- waldtest(null_model, full_model,
                    vcov = NeweyWest(full_model, prewhite = FALSE))

  dow_results[[coin]] <- list(coef = nw_coef, fit = full_model, Ftest = Ftest)
}

# Вывод по каждой монете
for (coin in short_names) {
  cat("\n=================================\n")
  cat(" Эффект понедельника:", coin, "\n")
  cat("=================================\n")
  print(dow_results[[coin]]$coef)
  cat("\n F-тест на совместную значимость дамми (Newey-West vcov):\n")
  print(dow_results[[coin]]$Ftest)
}



# Отдельная таблица-регрессия по каждой монете в панели Plots

for (coin in short_names) {
  
  
  
  coef_mat <- dow_results[[coin]]$coef
  
  
  coin_table <- data.frame(
    Variable  = rownames(coef_mat),
    Estimate  = coef_mat[, 1],
    Std_Error = coef_mat[, 2],
    t_value   = coef_mat[, 3],
    p_value   = coef_mat[, 4],
    row.names = NULL
  )
  
  coin_table[, c("Estimate", "Std_Error", "t_value", "p_value")] <-
    round(coin_table[, c("Estimate", "Std_Error", "t_value", "p_value")], 4)
  
  coin_table_plot <- tableGrob(
    coin_table,
    rows = NULL,
    theme = ttheme_minimal(
      core = list(
        fg_params = list(fontsize = 10)
        
      ),
      
      colhead = list(
        fg_params = list(fontsize = 11, fontface = "bold")
      )
    )
  )
  grid.newpage()
  grid.text(
    paste0("Эффект понедельника: ", coin),
    y = 0.92,
    gp = gpar(fontsize = 15, fontface = "bold")
  )
  
  pushViewport(viewport(y = 0.45, height = 0.75))
  grid.draw(coin_table_plot)
  popViewport()
  
}

# 5.3. График средних доходностей по дням недели (с 95%-ми ДИ)
mean_by_day <- returns_df %>%
  pivot_longer(all_of(short_names), names_to = "Coin", values_to = "Return") %>%
  group_by(Coin, weekday) %>%
  summarise(Mean = mean(Return),
            SE   = sd(Return) / sqrt(n()),
            .groups = "drop") %>%
  mutate(Coin = factor(Coin, levels = short_names))

p_dow <- ggplot(mean_by_day,
                aes(x = weekday, y = Mean * 100, fill = Coin)) +
  geom_col(position = "dodge", color = "white", linewidth = 0.2) +
  geom_errorbar(aes(ymin = (Mean - 1.96 * SE) * 100,
                    ymax = (Mean + 1.96 * SE) * 100),
                width = 0.3, color = "grey30") +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.3) +
  facet_wrap(~ Coin, ncol = 2, scales = "free_y") +
  labs(title = "Гипотеза 2. Средняя дневная лог-доходность по дням недели",
       subtitle = "Усики — 95% доверительные интервалы (нормальная аппроксимация)",
       x = NULL, y = "Средняя доходность, %") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")
print(p_dow)



# 5.4. GARCH(1,1) с дамми-переменными в уравнении дисперсии — Bitcoin

btc_returns <- as.numeric(log_returns$BTC)
btc_dates   <- index(log_returns)
btc_dow     <- weekdays(btc_dates)

# Дамми для дней Tuesday..Sunday (Monday — база)
day_levels  <- c("Tuesday", "Wednesday", "Thursday",
                 "Friday", "Saturday", "Sunday")
btc_dummies <- sapply(day_levels, function(d) as.numeric(btc_dow == d))
colnames(btc_dummies) <- paste0("D_", day_levels)

# Спецификация: sGARCH(1,1) с внешними регрессорами в уравнении дисперсии, среднее — константа, ошибки — t-распределение Стьюдента
spec_garch <- ugarchspec(
  variance.model = list(model = "sGARCH",
                        garchOrder = c(1, 1),
                        external.regressors = btc_dummies),
  mean.model     = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std"
)

# Подгонка модели в tryCatch на случай несходимости.
fit_garch <- tryCatch(
  ugarchfit(spec = spec_garch, data = btc_returns, solver = "hybrid"),
error = function(e) {
    message("GARCH не сошёлся: ", e$message)
    NULL
  }
)

if (!is.null(fit_garch)) {
  cat("\n=== GARCH(1,1) с дамми в дисперсии — BTC ===\n")
  garch_coef <- fit_garch@fit$matcoef
  print(round(garch_coef, 6))

  # Графики условной волатильности и стандартизованных остатков
  garch_sigma <- as.numeric(sigma(fit_garch))
  df_sigma <- data.frame(Date = btc_dates, Sigma = garch_sigma)
  p_sigma <- ggplot(df_sigma, aes(x = Date, y = Sigma)) +
    geom_line(color = "#B2182B") +
    labs(title = "BTC: условная волатильность по GARCH(1,1)",
         x = NULL, y = expression(sigma[t]))
  print(p_sigma)
}

# 5.5. Тест Краскела–Уоллиса — непараметрическая проверка робастности
# H0: распределение доходностей одинаково по дням недели.
cat("\n=== Тест Краскела–Уоллиса по дням недели ===\n")
kw_results <- data.frame(Coin = short_names,
                         Chi2 = NA_real_, df = NA_integer_,
                         pvalue = NA_real_)
for (i in seq_along(short_names)) {
  coin <- short_names[i]
  kw <- kruskal.test(returns_df[[coin]], returns_df$weekday)
  kw_results$Chi2[i]   <- round(as.numeric(kw$statistic), 3)
  kw_results$df[i]     <- as.integer(kw$parameter)
  kw_results$pvalue[i] <- round(kw$p.value, 4)
}
print(kw_results)

kw_table_plot <- tableGrob(
  kw_results,
  rows = NULL,
  theme = ttheme_minimal(
    core = list(
      
      fg_params = list(fontsize = 11)
      
    ),
    colhead = list(
      fg_params = list(fontsize = 12, fontface = "bold")
    )
  )
)
grid.newpage()
grid.draw(kw_table_plot)



##### 3. СТРУКТУРНЫЙ СДВИГ ПОСЛЕ ETF #####
# Точка разреза: 11.01.2024 — день запуска спотовых ETF на Bitcoin.
# Альтернативная точка для робастности: 11.11.2022 — крах FTX.

etf_date <- as.Date("2024-01-11")
ftx_date <- as.Date("2022-11-11")

# 6.1. Структурный сдвиг по моментуму
mom_df <- data.frame(
  Date = index(best_strat$returns),
  mom  = as.numeric(best_strat$returns)
)
mom_df$POST_etf <- as.numeric(mom_df$Date >= etf_date)
mom_df$POST_ftx <- as.numeric(mom_df$Date >= ftx_date)

# Основной разрез: ETF
fit_mom_etf <- lm(mom ~ POST_etf, data = mom_df)
nw_mom_etf  <- coeftest(fit_mom_etf,
                        vcov = NeweyWest(fit_mom_etf, prewhite = FALSE))
cat("\n=== H3, моментум, разрез по ETF (11.01.2024) ===\n")
print(nw_mom_etf)

cat(sprintf("\n  Средняя доходность моментума ДО ETF:    %.3f%%\n",
            mean(mom_df$mom[mom_df$POST_etf == 0]) * 100))
cat(sprintf("  Средняя доходность моментума ПОСЛЕ ETF: %.3f%%\n",
            mean(mom_df$mom[mom_df$POST_etf == 1]) * 100))

# Робастность: альтернативный разрез по дате FTX
fit_mom_ftx <- lm(mom ~ POST_ftx, data = mom_df)
nw_mom_ftx  <- coeftest(fit_mom_ftx,
                        vcov = NeweyWest(fit_mom_ftx, prewhite = FALSE))
cat("\n=== H3, моментум, альт. разрез по FTX (11.11.2022) ===\n")
print(nw_mom_ftx)

# 6.2. Структурный сдвиг по эффекту понедельника у Bitcoin (полный тест Чоу)
btc_df <- data.frame(
  Date = index(log_returns),
  ret  = as.numeric(log_returns$BTC)
)
btc_df$Monday    <- as.numeric(weekdays(btc_df$Date) == "Monday")
btc_df$POST_etf  <- as.numeric(btc_df$Date >= etf_date)
btc_df$Mon_x_ETF <- btc_df$Monday * btc_df$POST_etf

fit_btc_etf <- lm(ret ~ Monday + POST_etf + Mon_x_ETF, data = btc_df)
nw_btc_etf  <- coeftest(fit_btc_etf,
                        vcov = NeweyWest(fit_btc_etf, prewhite = FALSE))
cat("\n=== H3, BTC, эффект понедельника, разрез по ETF ===\n")
print(nw_btc_etf)
cat("\nИнтерпретация:\n")
cat("  Monday      — эффект понедельника В ПЕРВОМ подпериоде (до ETF).\n")
cat("  POST_etf    — общий сдвиг среднего после ETF (не специфичный для пн).\n")
cat("  Mon_x_ETF   — изменение собственно эффекта понедельника после ETF.\n")
cat("                Если коэф. < 0 и значим — эффект ослаб.\n")

# Робастность: разрез по FTX
btc_df$POST_ftx  <- as.numeric(btc_df$Date >= ftx_date)
btc_df$Mon_x_FTX <- btc_df$Monday * btc_df$POST_ftx

fit_btc_ftx <- lm(ret ~ Monday + POST_ftx + Mon_x_FTX, data = btc_df)
nw_btc_ftx  <- coeftest(fit_btc_ftx,
                        vcov = NeweyWest(fit_btc_ftx, prewhite = FALSE))
cat("\n=== H3, BTC, эффект понедельника, альт. разрез по FTX ===\n")
print(nw_btc_ftx)


# 6.3. Визуализация H3 — момент структурного сдвига для моментума
mom_df$cum <- cumprod(1 + mom_df$mom)

p_mom_chow <- ggplot(mom_df, aes(x = Date, y = cum)) +
  geom_line(color = "#1B7837", linewidth = 0.9) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = as.numeric(ftx_date),
             linetype = "dashed", color = "#B2182B") +
  geom_vline(xintercept = as.numeric(etf_date),
             linetype = "dashed", color = "#1F78B4") +
  annotate("text", x = ftx_date, y = max(mom_df$cum) * 0.95,
           label = "FTX  11.11.2022", angle = 90, vjust = -0.4,
           color = "#B2182B", size = 3.5) +
  annotate("text", x = etf_date, y = max(mom_df$cum) * 0.95,
           label = "ETF  11.01.2024", angle = 90, vjust = -0.4,
           color = "#1F78B4", size = 3.5) +
  labs(title = paste0("Накопленная доходность моментум-стратегии (J=",
                      J_best, ", K=", K_best, ") и точки структурных сдвигов"),
       x = NULL, y = "Накопленная стоимость 1 USD")
print(p_mom_chow)

# 6.4. Визуализация H3 — эффект понедельника по подпериодам
btc_long <- btc_df %>%
  mutate(weekday = weekdays(Date),
         period  = ifelse(POST_etf == 1, "После ETF", "До ETF")) %>%
  mutate(weekday = factor(weekday,
                          levels = c("Monday", "Tuesday", "Wednesday",
                                     "Thursday", "Friday", "Saturday", "Sunday")))

mean_btc_period <- btc_long %>%
  group_by(period, weekday) %>%
  summarise(Mean = mean(ret) * 100,
            SE   = sd(ret) / sqrt(n()) * 100,
            .groups = "drop")

p_btc_periods <- ggplot(mean_btc_period,
                        aes(x = weekday, y = Mean, fill = period)) +
  geom_col(position = position_dodge(0.9), color = "white", linewidth = 0.2) +
  geom_errorbar(aes(ymin = Mean - 1.96 * SE, ymax = Mean + 1.96 * SE),
                position = position_dodge(0.9), width = 0.3, color = "grey30") +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.3) +
  scale_fill_manual(values = c("До ETF" = "#FDB863", "После ETF" = "#5E3C99")) +
  labs(title = "BTC: средняя дневная лог-доходность по дням недели",
       subtitle = "Разрез по дате запуска спотовых ETF (11 января 2024 г.)",
       x = NULL, y = "Средняя доходность, %", fill = "Подпериод") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")
print(p_btc_periods)


#### 5. ИТОГОВАЯ СВОДКА РЕЗУЛЬТАТОВ ####
cat("\n\n#### ИТОГИ ####\n")
cat("\nH1 (моментум). Лучшая по t-статистике стратегия: J =", J_best,
    ", K =", K_best, "\n")
cat(sprintf("    Средняя недельная доходность: %.3f%%, t = %.3f, p = %.3f\n",
            results_jk$Mean_pct[best_idx], results_jk$tstat[best_idx],
            results_jk$pvalue[best_idx]))
cat("    α из регрессии на рынок:",
    round(coef(fit_factor)["(Intercept)"], 5),
    "(см. вывод выше для значимости).\n")

cat("\nH2 (день недели). F-тесты по монетам (с NW-vcov):\n")
for (coin in short_names) {
  ftest <- dow_results[[coin]]$Ftest
  cat(sprintf("    %s: F = %.3f, df = (%d, %d), p = %.4f\n",
              coin, ftest$F[2], ftest$Df[2], ftest$Res.Df[2], ftest$`Pr(>F)`[2]))
}

cat("\nH2 (день недели, Краскел–Уоллис):\n")
print(kw_results, row.names = FALSE)

cat("\nH3 (структурный сдвиг после ETF):\n")
cat("    Моментум, β2 (POST_etf):  ",
    sprintf("оценка = %.5f, p = %.4f\n",
            coef(fit_mom_etf)["POST_etf"],
            nw_mom_etf["POST_etf", "Pr(>|t|)"]))
cat("    BTC, β3 (Mon_x_ETF):      ",
    sprintf("оценка = %.5f, p = %.4f\n",
            coef(fit_btc_etf)["Mon_x_ETF"],
            nw_btc_etf["Mon_x_ETF", "Pr(>|t|)"]))

