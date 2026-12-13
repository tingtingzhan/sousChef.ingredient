
expect_no_error(object = {
  ls(pattern = '_cornbreadMix$|_cornMuffinMix$', envir = asNamespace('sousChef.nutrition')) |>
    lapply(FUN = as, Class = 'nutrition') |>
    lapply(FUN = as, Class = 'ingredient') |>
    lapply(FUN = as, Class = 'nutrition') |>
    do.call(what = 'nutritionlist', args = _) |> 
    as.matrix() |> 
    sort_by(c('fat', 'sugar')) |>
    print()
})
