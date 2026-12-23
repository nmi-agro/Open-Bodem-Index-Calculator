test_that('All OBIC tables with B_GWL_CLASS have the same values in them.', {
  ## find tables with B_GWL_CLASS column ====
  # dynamic file location
  tloc <- if(length(list.files("../testdata/"))>0){"../../data/"} else {'data/'}
  
  tbls <- gsub('\\.rda', '',list.files(path = tloc))
  
  gwl_tabs <- c() # empty vector to store tables
  
  # go through all OBIC objects, check if they are tables and have the right column
  for(tab in tbls){
    # load object
    load(paste0(tloc, tab, '.rda'))
    
    if(is.data.frame(get(tab)) &! tab %in% c('binnenveld')){ # binnenveld can be skipped as it is not referenced by functions
      # get tab colnames
      tab_cnames <- names(get(tab))
      
      if('B_GWL_CLASS' %in% tab_cnames){
        gwl_tabs <- c(gwl_tabs, tab)
      }
    }
  }
  
  expect_true(all(unique(nleach_table$B_GWL_CLASS) %in% waterstress.obic$B_GWL_CLASS),
              label = glue::glue('Not all nleach_table$B_GWL_CLASS are in waterstress.obic$B_GWL_CLASS.
                                 nleach_table$B_GWL_CLASS has additional elements:\n
                                 {list(unique(nleach_table$B_GWL_CLASS[!nleach_table$B_GWL_CLASS %in% waterstress.obic$B_GWL_CLASS]))}'))
  expect_true(all(unique(waterstress.obic$B_GWL_CLASS) %in% nleach_table$B_GWL_CLASS),
              label = glue::glue('Not all waterstress.obic$B_GWL_CLASS are in nleach_table$B_GWL_CLASS.
                                 waterstress.obic$B_GWL_CLASS has additional elements:\n
                                 {list(unique(waterstress.obic$B_GWL_CLASS[!waterstress.obic$B_GWL_CLASS %in% nleach_table$B_GWL_CLASS]))}'))
  
})

test_that('crops.obic$crop_waterstress and waterstress.obic$cropname have matching values.', {
  crop_ws <- unique(OBIC::crops.obic$crop_waterstress[!OBIC::crops.obic$crop_waterstress %in% c('natuur', 'overig')])
  ws_crop <- unique(OBIC::waterstress.obic$cropname)

  expect_true(
    all(crop_ws %in% ws_crop),
    label = glue::glue(
      'Not all crops.obic$crop_waterstress are in waterstress.obic$cropname.\n',
      'crops.obic$crop_waterstress has additional elements:\n',
      '{list(crop_ws[!crop_ws %in% ws_crop])}'
    )
  )
  expect_true(
    all(ws_crop %in% crop_ws),
    label = glue::glue(
      'Not all waterstress.obic$cropname are in crops.obic$crop_waterstress.\n',
      'waterstress.obic$cropname has additional elements:\n',
      '{list(ws_crop[!ws_crop %in% crop_ws])}'
    )
  )
})