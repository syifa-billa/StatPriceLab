#' Analyze Food Price Data Gaps
#'
#' @description
#' Summarizes missing and invalid food price data for each
#' commodity, including the number and percentage of gaps,
#' the longest gap sequence, and the dates marking the gap
#' period.
#'
#' @param data A data.frame containing a date column as the
#'   first column and at least one commodity price column.
#'   Price values are considered valid if they are finite,
#'   non-missing, and greater than zero. Other values are
#'   treated as gaps.
#'
#' @return A data.frame containing one row per commodity,
#'   with the following columns:
#'   \describe{
#'     \item{Komoditas}{The commodity name.}
#'     \item{Total_Pengamatan}{The total number of observations.}
#'     \item{Data_Valid}{The number of valid price observations.}
#'     \item{Jumlah_Data_Hilang}{The number of missing or invalid
#'       price observations.}
#'     \item{Persentase_Data_Hilang}{The percentage of missing
#'       or invalid observations, rounded to two decimal places.}
#'     \item{Jumlah_Rentetan_Gap}{The number of consecutive
#'       gap sequences.}
#'     \item{Gap_Terpanjang}{The length of the longest gap
#'       sequence, measured in observations.}
#'     \item{Tanggal_Awal_Gap}{The date of the first gap
#'       observation, or NA if no gaps exist.}
#'     \item{Tanggal_Akhir_Gap}{The date of the last gap
#'       observation, or NA if no gaps exist.}
#'   }
#'
#' @details
#' A price observation is considered a gap if its value is
#' missing, non-finite, or less than or equal to zero.
#' Consecutive gap observations are counted as one sequence.
#' The longest gap is measured by the number of observations,
#' not by elapsed calendar days.
#'
#' @export
#'
#' @examples
#' data <- data.frame(
#'   Tanggal = as.Date(c("2023-01-01", "2023-01-02",
#'                       "2023-01-03", "2023-01-04",
#'                       "2023-01-05")),
#'   Beras = c(100, NA, NA, 105, 110),
#'   Gula = c(14000, 14100, 0, NA, 14300)
#' )
#' pangan_gap(data)
pangan_gap <-
function (data)
{
    data <- as.data.frame(data)
    if (ncol(data) < 2) {
        stop("Data harus berisi kolom tanggal dan minimal satu kolom harga.")
    }
    tanggal <- data[[1]]
    if (!inherits(tanggal, "Date")) {
        tanggal <- as.Date(tanggal)
    }
    hasil <- lapply(names(data)[-1], function(nama) {
        x <- suppressWarnings(as.numeric(as.character(data[[nama]])))
        valid <- is.finite(x) & !is.na(x) & x > 0
        gap <- !valid
        kelompok <- cumsum(c(TRUE, diff(gap) != 0))
        rentetan <- rle(gap)
        panjang_gap <- rentetan$lengths[rentetan$values]
        indeks_gap <- which(gap)
        awal <- if (length(indeks_gap))
            min(indeks_gap)
        else NA_integer_
        akhir <- if (length(indeks_gap))
            max(indeks_gap)
        else NA_integer_
        data.frame(Komoditas = nama, Total_Pengamatan = length(x),
            Data_Valid = sum(valid), Jumlah_Data_Hilang = sum(gap),
            Persentase_Data_Hilang = round(mean(gap) * 100, 2),
            Jumlah_Rentetan_Gap = sum(rentetan$values), Gap_Terpanjang = if (length(panjang_gap))
                max(panjang_gap)
            else 0, Tanggal_Awal_Gap = if (!is.na(awal))
                tanggal[awal]
            else as.Date(NA), Tanggal_Akhir_Gap = if (!is.na(akhir))
                tanggal[akhir]
            else as.Date(NA), check.names = FALSE)
    })
    hasil <- do.call(rbind, hasil)
    rownames(hasil) <- NULL
    hasil
}
