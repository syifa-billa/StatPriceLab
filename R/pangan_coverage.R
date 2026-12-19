#' Analyze Food Price Data Coverage
#'
#' @description
#' Calculates the coverage of valid commodity price data
#' for each date and classifies the coverage into quality
#' categories based on the percentage of valid commodity prices.
#'
#' @param data A data.frame containing a date column as the
#'   first column and at least one commodity price column.
#'   Price values are considered valid if they are finite,
#'   non-missing, and greater than zero.
#'
#' @return A data.frame containing the coverage results with
#'   the following columns:
#'   \describe{
#'     \item{Tanggal}{The observation date.}
#'     \item{Total_Komoditas}{The total number of commodity
#'       price columns.}
#'     \item{Komoditas_Valid}{The number of commodities with
#'       valid prices for each date.}
#'     \item{Komoditas_Tidak_Valid}{The number of commodities
#'       with invalid or missing prices for each date.}
#'     \item{Cakupan_Persen}{The percentage of valid commodity
#'       prices, rounded to two decimal places.}
#'     \item{Status_Cakupan}{The coverage classification:
#'       "Sangat Baik", "Baik", "Sedang", or "Rendah".}
#'   }
#'
#' @details
#' Coverage is calculated as the number of valid commodity
#' prices divided by the total number of commodities,
#' multiplied by 100. Coverage is classified as follows:
#' 95 percent or higher is "Sangat Baik", 80 to less than
#' 95 percent is "Baik", 60 to less than 80 percent is
#' "Sedang", and below 60 percent is "Rendah".
#'
#' @export
#'
#' @examples
#' data <- data.frame(
#'   Tanggal = as.Date(c("2023-01-01", "2023-01-02",
#'                       "2023-01-03")),
#'   Beras = c(100, 101, NA),
#'   Gula = c(14000, NA, 14200),
#'   Minyak = c(15000, 15100, 15200)
#' )
#' pangan_coverage(data)
pangan_coverage <-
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
    kolom_harga <- names(data)[-1]
    total_komoditas <- length(kolom_harga)
    matriks_valid <- sapply(kolom_harga, function(nama) {
        x <- suppressWarnings(as.numeric(as.character(data[[nama]])))
        is.finite(x) & !is.na(x) & x > 0
    })
    if (is.null(dim(matriks_valid))) {
        matriks_valid <- matrix(matriks_valid, ncol = 1)
    }
    jumlah_valid <- rowSums(matriks_valid)
    jumlah_tidak_valid <- total_komoditas - jumlah_valid
    cakupan <- jumlah_valid/total_komoditas * 100
    status <- ifelse(cakupan >= 95, "Sangat Baik", ifelse(cakupan >=
        80, "Baik", ifelse(cakupan >= 60, "Sedang", "Rendah")))
    hasil <- data.frame(Tanggal = tanggal, Total_Komoditas = total_komoditas,
        Komoditas_Valid = jumlah_valid, Komoditas_Tidak_Valid = jumlah_tidak_valid,
        Cakupan_Persen = round(cakupan, 2), Status_Cakupan = status)
    hasil
}
