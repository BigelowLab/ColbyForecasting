# usage: Rscript ~/ColbyForecasting/scripts/run_version.R [--] [--help] [--scientificname SCIENTIFICNAME] [--version VERSION]
# 
# Run a species-version through model building and prediction
# 
# flags:
#   -h, --help            show this help message and exit
# 
# optional arguments:
#   -s, --scientificname  the species [default: Mola mola]
#   -v, --version         the version [default: v1.00]


source("~/ColbyForecasting/setup.R")

Args = argparser::arg_parser("Run a species-version through model building and prediction",
                             name = "run_version.R", 
                             hide.opts = TRUE) |>
  argparser::add_argument("--scientificname",
               help = "the species",
               default = "Mola mola",
               type = "character") |>  
  argparser::add_argument("--version",
               help = "the version",
               default = 'v1.00',
               type = "character") |>
  argparser::parse_args()

cfg = try(read_config(scientificname = Args$scientificname,
                  version = Args$version))

if (inherits(cfg, "try-error")){
  stop("configuration file not find - please check spelling, etc")
}

cfg = run_all(cfg)

message(sprintf("completed %s version %s", Args$scientificname, Args$version))

quit(save = "no", status = 0)


