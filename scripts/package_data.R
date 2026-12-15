# A silly script to package up the data directory - only runnable by Ben or Nick on
# ecocast.

devmode = system("hostname", intern = TRUE) == "ecocast" && 
  system("whoami", intern = TRUE) %in% c("nrecord", "btupper")

if (!devmode) {
  stop("please do not run this unless you are Ben or Nick working on ecocast")
}

path = "/mnt/s1/projects/ecocast/projects/ColbyForecasting/data"

ok = compressr::pack(path,
                     form = "zip",
                     filename ="ColbyForecasting_data.zip")
