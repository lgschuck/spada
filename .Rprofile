if(interactive()){

  # repo <- 'https://packagemanager.posit.co/cran/2026-01-30'
  # names(repo) <- 'posit_30012026'
  # options(repos = repo)
  #.libPaths('../.spada_libs/repo_20260130/')

  repo <- 'https://cloud.r-project.org'
  names(repo) <- 'cran'
  options(repos = repo)
  rm(repo)

  if(getRversion() == '4.5.3'){
    .libPaths('../.spada_libs/r4.5_cran/')
  } else if(getRversion() == '4.6.1'){
    .libPaths('../.spada_libs/r4.6_cran/')
  } else if(getRversion() == '4.6.2'){
    .libPaths('../.spada_libs/r4.62_cran/')
  } else{
    .libPaths('../.spada_libs/cran/')
  }
}
