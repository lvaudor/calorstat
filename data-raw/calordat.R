iris_geom <- prepare_iris_geom()
calordat <- prepa_data(iris_geom)
usethis::use_data(calordat, overwrite=TRUE)
