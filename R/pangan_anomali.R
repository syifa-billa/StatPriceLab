#' Detect Food Price Anomalies
#'
#' @description
#' Detects unusual food price changes using Z-scores
#' calculated from consecutive percentage price changes.
#' Changes that exceed the specified threshold are classified
#' as spikes or drops.
#'
#' @param data A data.frame containing a date column as the
#'   first column and at least one commodity price column.
#'   Price values are converted to numeric, and non-finite,
#'   missing, or non-positive values are treated as missing.
#' @param ambang A positive numeric value specifying the
#'   Z-score threshold for classifying anomalies. Defaults to 3.
#'
#' @return A data.frame containing only detected price anomalies
#'   with the columns Tanggal, Komoditas, Perubahan_Persen,
#'   Z_Score, and Status. The Status column contains either
#'   "Spike" or "Drop". Returns an empty data.frame if no
#'   anomalies are detected.
#'
#' @details
#' Percentage changes are calculated relative to the previous
#' observation. Z-scores are calculated when at least two valid
#' percentage changes are available and their standard deviation
#' is greater than zero. Observations without a calculable
#' Z-score are not classified as anomalies.
#'
#' @export
#'
#' @examples
#' data <- data.frame(
#'   Tanggal = as.Date(c("2023-01-01", "2023-01-02",
#'                       "2023-01-03", "2023-01-04",
#'                       "2023-01-05")),
#'   Beras = c(100, 101, 100, 150, 100)
#' )
#' pangan_anomali(data, ambang = 1)
pangan_anomali <-
function (data, ambang = 3)
{
    data <- as.data.frame(data)
    if (ncol(data) < 2) {
        stop("Data harus berisi kolom tanggal dan minimal satu kolom harga.")
    }
    if (!is.numeric(ambang) || length(ambang) != 1 || !is.finite(ambang) ||
        ambang <= 0) {
        stop("'ambang' harus berupa satu angka positif.")
    }
    tanggal <- data[[1]]
    if (!inherits(tanggal, "Date")) {
        tanggal <- as.Date(tanggal)
    }
    daftar_hasil <- lapply(names(data)[-1], function(nama) {
        x <- suppressWarnings(as.numeric(as.character(data[[nama]])))
        x[!is.finite(x) | is.na(x) | x <= 0] <- NA_real_
        sebelumnya <- c(NA_real_, utils::head(x, -1))
        valid <- !is.na(x) & !is.na(sebelumnya)
        perubahan_persen <- rep(NA_real_, length(x))
        perubahan_persen[valid] <- (x[valid] - sebelumnya[valid])/sebelumnya[valid] *
            100
        nilai_valid <- perubahan_persen[valid]
        rata <- if (length(nilai_valid))
            mean(nilai_valid)
        else NA_real_
        simpangan <- if (length(nilai_valid) >= 2) {
            stats::sd(nilai_valid)
        }
        else {
            NA_real_
        }
        z <- rep(NA_real_, length(x))
        if (is.finite(simpangan) && simpangan > 0) {
            z[valid] <- (perubahan_persen[valid] - rata)/simpangan
        }
        status <- rep(NA_character_, length(x))
        status[valid] <- "Normal"
        status[!is.na(z) & z >= ambang] <- "Spike"
        status[!is.na(z) & z <= -ambang] <- "Drop"
        data.frame(Tanggal = tanggal, Komoditas = nama, Perubahan_Persen = perubahan_persen,
            Z_Score = z, Status = status)
    })
    hasil <- do.call(rbind, daftar_hasil)
    rownames(hasil) <- NULL
    hasil[!is.na(hasil$Status) & hasil$Status %in% c("Spike",
        "Drop"), ]
}
