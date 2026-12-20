# From project root: Rscript 03_R_Scripts/Validation/heldout_stops.R
source("03_R_Scripts/Models/simulator_profiles.R")
source("03_R_Scripts/Validation/dry_finishers.R")
tables <- "06_Outputs/Tables"
profiles <- build_simulator_profiles(training_end = 2024)
races <- read.csv(file.path(tables, "Historical_race_summary.csv"))
eligible <- subset(races, year == 2025 & sc_deploy == 0 & vsc_deploy == 0 & red_flag == 0 &
                     intermediate_laps == 0 & wet_laps == 0)
laps <- read.csv("02_Data/Processed/Historical_driver_laps.csv")
laps <- subset(laps, session_key %in% eligible$session_key)
audit <- read.csv(file.path(tables,"Historical_classification_audit.csv"))
results <- dry_finishers(laps, eligible, audit)[c("circuit", "driver", "laps", "start", "actual_stops")]
node <- Sys.which("node")
if (!nzchar(node)) node <- file.path(Sys.getenv("ProgramFiles"),"RStudio/resources/app/bin/node/node.exe")
if (!file.exists(node)) stop("Install Node.js or use the Node executable included with RStudio.")
inputs <- c(tempfile(),tempfile())
write.table(profiles,inputs[1],sep="\t",quote=FALSE,row.names=FALSE)
write.table(results,inputs[2],sep="\t",quote=FALSE,row.names=FALSE)
scores <- system2(node,c("03_R_Scripts/Validation/heldout_plans.cjs",shQuote(inputs)),stdout=TRUE)
stopifnot(is.null(attr(scores,"status")), length(scores)==nrow(results), all(grepl("^[0-9]+$",scores)))
results$model_stops <- as.integer(scores)
results <- results[order(results$circuit,results$driver),]
write.csv(results,file.path(tables,"Simulator_2025_heldout_stops.csv"),row.names=FALSE)
print(aggregate(cbind(model = model_stops == actual_stops,one_stop = actual_stops == 1) ~ circuit,results,mean))
print(with(results,c(cars=nrow(results), model=sum(model_stops==actual_stops),one_stop=sum(actual_stops==1))))

# Ex-post attribution: swap one input family at a time and reoptimise both plans.
# Test-year observations enter only these sensitivity columns.
dry <- subset(laps, tyre_family == "SLICK" & compound %in% c("SOFT","MEDIUM","HARD") & !is.na(stint))
phases <- read.csv("02_Data/Processed/Historical_lap_conditions.csv")
clean <- simulator_green_laps(dry, phases)
age <- aggregate(tyre_age_at_lap_start ~ session_key + driver_number + stint + compound, dry, max)
pit <- read.csv(file.path(tables,"Historical_matched_pit_stops.csv"))
probes <- do.call(rbind,lapply(seq_len(nrow(eligible)),function(i) {
  session <- eligible$session_key[i]
  circuit <- eligible$circuit_short_name[i]
  fit <- simulator_wear(subset(clean, session_key == session))
  x <- profiles[profiles$circuit == circuit,]
  for (tyre in names(fit$slope)) {
    ages <- age$tyre_age_at_lap_start[age$session_key == session & age$compound == tyre]+1
    if (length(ages)>=3) x[[paste0("life_",tyre)]] <- round(unname(quantile(ages,.9)),1)
    x[[paste0("wear_",tyre)]] <- round(fit$slope[tyre],5)
    x[[paste0("offset_",tyre)]] <- round(fit$offset[tyre],3)
  }
  loss <- subset(pit,session_key==session & state=="GREEN" & reason=="included")$estimated_loss_s
  x$matched_pits <- length(loss)
  x$pit_2025_s <- if (length(loss)>=3) median(loss) else NA_real_
  x
}))
probe_path <- tempfile()
write.table(probes,probe_path,sep="\t",quote=FALSE,row.names=FALSE)
output <- system2(node,c("03_R_Scripts/Validation/heldout_plans.cjs",shQuote(c(inputs,probe_path))),stdout=TRUE)
stopifnot(is.null(attr(output,"status")))
diagnosis <- read.delim(text=paste(output,collapse="\n"),header=FALSE,col.names=c("circuit","laps","start",
  "one_stop_route","two_stop_route","tyre_gain_s","pit_cost_s","net_gain_s","net_with_2025_wear_s",
  "net_with_2025_life_s","net_with_2025_offset_s","net_with_one_soft_set_s"))
diagnosis <- merge(diagnosis,probes[c("circuit","matched_pits","pit_2025_s")],by="circuit")
diagnosis$net_with_2025_pit_s <- diagnosis$tyre_gain_s-diagnosis$pit_2025_s
counts <- aggregate(cbind(drivers=rep(1,nrow(results)),actual_one=results$actual_stops==1,
                          actual_two=results$actual_stops==2) ~ circuit + laps + start,results,sum)
diagnosis <- merge(diagnosis,counts,by=c("circuit","laps","start"))
stopifnot(sum(diagnosis$drivers)==nrow(results))
for (name in grep("_s$",names(diagnosis),value=TRUE)) diagnosis[[name]] <- round(diagnosis[[name]],3)
write.csv(diagnosis,file.path(tables,"Simulator_2025_stop_margins.csv"),row.names=FALSE,na="")
