.band_order <- c(
  "160M", "80M", "60M", "40M", "30M", "20M",
  "17M", "15M", "12M", "10M", "6M", "2M", "70CM"
)

.order_bands <- function(bands) {
  present <- unique(bands)
  c(
    intersect(.band_order, present),
    setdiff(sort(present), .band_order)
  )
}
