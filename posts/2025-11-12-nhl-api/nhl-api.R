test <- httr::GET("https://api-web.nhle.com/v1/score/2023-11-10") |> 
  httr::content() |> 
  purrr::pluck("data") |> 
  tibble::tibble(data = _) |> 
  tidyr::unnest_wider(data)


