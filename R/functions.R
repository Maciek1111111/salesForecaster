#' Wczytywanie danych sprzedażowych z automatycznym mapowaniem typów
#'
#' @param path Ścieżka do pliku CSV.
#' @return Obiekt klasy tibble.
#' @export
#' @importFrom readr read_csv
#' @importFrom dplyr mutate
#' @importFrom lubridate as_date
load_sales_data <- function(path) {
  if (!file.exists(path)) stop(paste("Plik nie istnieje pod ścieżką:", path))
  df <- readr::read_csv(path, show_col_types = FALSE)
  if ("date" %in% colnames(df)) {
    df <- df %>% dplyr::mutate(date = lubridate::as_date(date))
  }
  return(df)
}

#' Walidacja jakości szeregu czasowego sprzedaży
#'
#' @param data Ramka danych.
#' @param date_col Nazwa kolumny z datą.
#' @param id_cols Klucze identyfikacyjne.
#' @param sales_col Kolumna ze sprzedażą.
#' @return Lista z raportem i flagą is_valid.
#' @export
validate_sales_ts <- function(data, date_col = "date", id_cols = c("store_nbr", "family"), sales_col = "sales") {
  required_cols <- c(date_col, id_cols, sales_col)
  missing_cols <- setdiff(required_cols, colnames(data))

  if (length(missing_cols) > 0) {
    warning("Brak wymaganych kolumn: ", paste(missing_cols, collapse = ", "))
    return(list(is_valid = FALSE, error = "Brak kolumn"))
  }

  report <- list()
  is_valid <- TRUE

  dates <- data[[date_col]]
  if (!lubridate::is.Date(dates) && !lubridate::is.POSIXt(dates)) {
    report$date_status <- "Niepoprawny format daty"
    is_valid <- FALSE
  } else {
    report$date_status <- "OK"
  }

  report$total_na <- sum(is.na(data))
  report$sales_na <- sum(is.na(data[[sales_col]]))
  report$negative_sales <- sum(data[[sales_col]] < 0, na.rm = TRUE)

  if (report$negative_sales > 0) report$sales_status <- "Wykryto ujemne wartosci sprzedazy"
  else report$sales_status <- "OK"

  report$is_valid <- is_valid
  return(report)
}

#' Zaawansowane czyszczenie danych
#'
#' @param data Zbiór danych.
#' @param date_col Kolumna z datą.
#' @param id_cols Kolumny grupujące.
#' @param sales_col Kolumna sprzedaży.
#' @param fill_na Metoda obsługi braków ("zero" lub "drop").
#' @param aggregate_by Agregacja ("day", "week", "month").
#' @param sort_data Czy sortować dane.
#' @return Oczyszczona ramka danych.
#' @export
clean_sales_ts <- function(data, date_col = "date", id_cols = c("store_nbr", "family"),
                           sales_col = "sales", fill_na = "zero", aggregate_by = NULL, sort_data = TRUE) {

  cleaned_data <- data

  if (fill_na == "zero") {
    cleaned_data <- cleaned_data %>%
      dplyr::mutate(dplyr::across(dplyr::all_of(sales_col), ~ tidyr::replace_na(.x, 0)))
  } else if (fill_na == "drop") {
    cleaned_data <- cleaned_data %>%
      dplyr::filter(!is.na(.data[[sales_col]]))
  }

  if (!is.null(aggregate_by) && aggregate_by %in% c("day", "week", "month")) {
    cleaned_data[[date_col]] <- lubridate::floor_date(cleaned_data[[date_col]], unit = aggregate_by)
  }

  cleaned_data <- cleaned_data %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(c(date_col, id_cols)))) %>%
    dplyr::summarise(
      dplyr::across(tidyselect::where(is.numeric), ~ sum(.x, na.rm = TRUE)),
      dplyr::across(tidyselect::where(is.character), ~ dplyr::first(.x)),
      .groups = "drop"
    )

  if (sort_data) cleaned_data <- cleaned_data %>% dplyr::arrange(dplyr::across(dplyr::all_of(c(id_cols, date_col))))

  return(cleaned_data)
}

#' Obliczanie metryk biznesowych
#'
#' @param data Oczyszczone dane.
#' @param date_col Kolumna daty.
#' @param id_cols Kolumny grupujące.
#' @param sales_col Kolumna ze sprzedażą.
#' @param promo_col Kolumna z promocją.
#' @param rolling_window Okno średniej kroczącej.
#' @return Lista z danymi i podsumowaniem.
#' @export
compute_sales_metrics <- function(data, date_col = "date", id_cols = c("store_nbr", "family"),
                                  sales_col = "sales", promo_col = "onpromotion", rolling_window = 7) {

  has_promo <- promo_col %in% colnames(data)

  processed_data <- data %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(id_cols))) %>%
    dplyr::arrange(.data[[date_col]], .by_group = TRUE) %>%
    dplyr::mutate(
      rolling_mean = slider::slide_dbl(.data[[sales_col]], mean, .before = rolling_window - 1, .complete = FALSE)
    ) %>%
    dplyr::ungroup()

  summary_metrics <- data %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(id_cols))) %>%
    dplyr::arrange(.data[[date_col]], .by_group = TRUE) %>%
    dplyr::summarise(
      total_sales = sum(.data[[sales_col]], na.rm = TRUE),
      avg_sales = mean(.data[[sales_col]], na.rm = TRUE),
      sales_volatility = stats::sd(.data[[sales_col]], na.rm = TRUE),
      .groups = "drop"
    )

  return(list(detailed_data = processed_data, summary_metrics = summary_metrics))
}

#' Wizualizacja trendów sprzedaży
#'
#' @param data Tabela z metrykami.
#' @param title Tytuł wykresu.
#' @return Wykres ggplot2.
#' @export
plot_sales_trends <- function(data, title = "Analiza Szeregów Czasowych Sprzedaży") {
  p <- ggplot2::ggplot(data, ggplot2::aes(x = date)) +
    ggplot2::geom_line(ggplot2::aes(y = sales), color = "blue", alpha = 0.5) +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = title, x = "Data", y = "Sprzedaż")
  return(p)
}

#' Prognozowanie Hybrydowe (ARIMA i Prophet)
#'
#' @param data Szereg czasowy (date, sales).
#' @param horizon Okres prognozy (dni).
#' @return Tabela z prognozami.
#' @export
create_prognosis <- function(data, horizon = 30) {
  timeseries_vector <- stats::ts(data$sales, frequency = 7)
  arima_fit <- forecast::auto.arima(timeseries_vector)
  arima_pred <- forecast::forecast(arima_fit, h = horizon)

  prophet_input <- data %>% dplyr::select(ds = date, y = sales)
  prophet_fit <- prophet::prophet(prophet_input, yearly.seasonality = TRUE, weekly.seasonality = TRUE, daily.seasonality = FALSE)
  future_dates_df <- prophet::make_future_dataframe(prophet_fit, periods = horizon)
  prophet_pred <- stats::predict(prophet_fit, future_dates_df)

  timeline <- seq(max(data$date) + 1, by = "day", length.out = horizon)

  return(tibble::tibble(
    date = timeline,
    arima_projection = as.numeric(arima_pred$mean),
    prophet_projection = utils::tail(prophet_pred$yhat, horizon)
  ))
}

