# Run from this folder: Rscript --vanilla run_all.R
(function() {
 files <- unlist(lapply(sys.frames(), function(fr) if(exists("ofile",fr,inherits=FALSE)) get("ofile",fr) else character()))
 arg <- grep("^--file=",commandArgs(FALSE),value=TRUE)
 here <- if(length(files)) tail(files,1) else if(length(arg)) sub("^--file=","",arg[1]) else "run_all.R"
 root <- dirname(normalizePath(here,mustWork=TRUE))
 old <- getwd(); on.exit(setwd(old)); setwd(root)
 .libPaths(c(file.path(root,".library"),.libPaths()))
 source("analysis.R",local=TRUE)
 argv <- commandArgs(TRUE)
 # Internal child mode keeps every analysis in a fresh R process.
 if(length(argv) && argv[1]=="--stage") {
  cfg <- readRDS(argv[3]); stage <- argv[2]
  stopifnot(stage %in% names(stages))
  setwd(file.path(cfg$output_dir,stage)); options(device="pdf",warn=1)
  tryCatch({
   stages[[stage]](cfg)
   writeLines(capture.output(sessionInfo()),"sessionInfo.txt")
   grDevices::graphics.off()
  },error=function(e) {
   writeLines(capture.output(sessionInfo()),"sessionInfo.txt")
   message("STAGE FAILED: ",conditionMessage(e)); quit(status=1)
  })
  return(invisible(TRUE))
 }
 invisible(lapply(c("analysis.R","run_all.R","setup.R"),parse))
 require_packages(packages)
 if("--check" %in% argv) {message("Syntax and dependencies OK."); return(invisible(TRUE))}
 cfg <- list(input_file=file.path(root,"love_may.xls"), id="id", outcomes=c("Q276","Q277"),
             seed=20261219L, legacy_bootstrap=2000L, composite_repetitions=1000L, package_root=root)
 stopifnot(file.exists(cfg$input_file))
 cfg$output_dir <- file.path(root,"results",paste0(format(Sys.time(),"run_%Y%m%d_%H%M%S"),"_",Sys.getpid()))
 dir.create(cfg$output_dir,recursive=TRUE)
 cfg$raw_file <- file.path(cfg$output_dir,"analysis_data_raw.rds")
 cfg$imputed_file <- file.path(cfg$output_dir,"analysis_data_imputed.rds")
 config_file <- file.path(cfg$output_dir,"configuration.rds"); saveRDS(cfg,config_file)
 writeLines(capture.output(dput(cfg)),file.path(cfg$output_dir,"configuration.txt"))
 write.csv(data.frame(File="love_may.xls",MD5=unname(tools::md5sum(cfg$input_file))),file.path(cfg$output_dir,"input_fingerprint.csv"),row.names=FALSE)
 statuses <- list()
 for(stage in names(stages)) {
  dest <- file.path(cfg$output_dir,stage); dir.create(dest)
  message("Running ",stage)
  start <- Sys.time()
  code <- system2(file.path(R.home("bin"),"Rscript"),
    c("--vanilla",shQuote(file.path(root,"run_all.R")),"--stage",shQuote(stage),shQuote(config_file)),
    stdout=file.path(dest,"console.log"),stderr=file.path(dest,"console.log"))
  statuses[[stage]] <- data.frame(Stage=stage,Status=if(code==0) "COMPLETE" else "FAILED",Exit_code=code,
                                Seconds=as.numeric(difftime(Sys.time(),start,units="secs")))
  write.csv(do.call(rbind,statuses),file.path(cfg$output_dir,"run_status.csv"),row.names=FALSE)
  if(code!=0) stop("Stage failed: ",stage,". Inspect ",file.path(dest,"console.log"))
 }
 writeLines(capture.output(sessionInfo()),file.path(cfg$output_dir,"sessionInfo.txt"))
 message("All seven stages complete. Results: ",cfg$output_dir)
})()
