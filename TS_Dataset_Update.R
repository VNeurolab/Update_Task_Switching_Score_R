library(openxlsx)

#=========== Configuration ===================
Path        <- "Dummy/"   # Folder with CSV files
Excel_Path  <- "Output.xlsx"  # Output workbook

Department  <- ""     # Fill if known, or leave blank
Division    <- ""     # Fill if known, or leave blank
Date        <- ""     # Fill if known (e.g. "2024-01-01"), or leave blank


#=========== Name Parser =====================
# Splits a CamelCase name string into words separated by spaces.
# Rules:
#   - A new word starts before any uppercase letter that follows a lowercase letter
#     e.g. "FeliaRachmila"  -> "Felia Rachmila"
#   - Single uppercase letters are treated as individual initials
#     e.g. "AhmadSZuhri"   -> "Ahmad S Zuhri"
parse_name <- function(raw) {
  # Insert a space before every uppercase letter that follows a lowercase letter
  spaced <- gsub("([a-z])([A-Z])", "\\1 \\2", raw)
  spaced
}


#=========== Norm Constants ==================
mu_cost    <- 0.391665439
sd_cost    <- 0.078607686
mu_acc     <- 0.739805755
sd_acc     <- 0.602599911
mu_product <- -3.963510291
sd_product <- 1.599166083

Ideals     <- 2


#=========== CAD Helper Functions ============
excel_percentile <- function(sw, rt, k) {
  sw <- as.numeric(sw)
  rt <- as.numeric(rt)
  rt_for_pct <- ifelse(!is.na(sw) & sw == 1,
                       ifelse(is.na(rt), 0, rt),
                       NA)
  rt_for_pct <- rt_for_pct[!is.na(rt_for_pct)]
  if (length(rt_for_pct) < 2) return(NA_real_)
  as.numeric(quantile(rt_for_pct, probs = k, type = 7))
}

compute_cad_slow <- function(sw, rt, co) {
  sw <- as.numeric(sw); rt <- as.numeric(rt); co <- as.numeric(co)
  thr <- excel_percentile(sw, rt, 2/3)
  if (is.na(thr)) return(NA_real_)
  mask <- !is.na(sw) & sw == 1 & !is.na(rt) & rt >= thr
  if (!any(mask)) return(NA_real_)
  mean(co[mask], na.rm = TRUE)
}

compute_cad_fast <- function(sw, rt, co) {
  sw <- as.numeric(sw); rt <- as.numeric(rt); co <- as.numeric(co)
  thr <- excel_percentile(sw, rt, 1/3)
  if (is.na(thr)) return(NA_real_)
  mask <- !is.na(sw) & sw == 1 & (is.na(rt) | rt <= thr)
  if (!any(mask)) return(NA_real_)
  mean(co[mask], na.rm = TRUE)
}

compute_cad_r_slow <- function(sw, rt, co) {
  sw <- as.numeric(sw); rt <- as.numeric(rt); co <- as.numeric(co)
  rt_for_pct <- ifelse(!is.na(sw) & sw == 0,
                       ifelse(is.na(rt), 0, rt),
                       NA)
  rt_for_pct <- rt_for_pct[!is.na(rt_for_pct)]
  if (length(rt_for_pct) < 2) return(NA_real_)
  thr <- as.numeric(quantile(rt_for_pct, probs = 2/3, type = 7))
  mask <- !is.na(sw) & sw == 0 & !is.na(rt) & rt >= thr
  if (!any(mask)) return(NA_real_)
  mean(co[mask], na.rm = TRUE)
}

compute_cad_r_fast <- function(sw, rt, co) {
  sw <- as.numeric(sw); rt <- as.numeric(rt); co <- as.numeric(co)
  rt_for_pct <- ifelse(!is.na(sw) & sw == 0,
                       ifelse(is.na(rt), 0, rt),
                       NA)
  rt_for_pct <- rt_for_pct[!is.na(rt_for_pct)]
  if (length(rt_for_pct) < 2) return(NA_real_)
  thr <- as.numeric(quantile(rt_for_pct, probs = 1/3, type = 7))
  mask <- !is.na(sw) & sw == 0 & (is.na(rt) | rt <= thr)
  if (!any(mask)) return(NA_real_)
  mean(co[mask], na.rm = TRUE)
}


#=========== Scoring Function ================
TS_Scoring <- function(New_Data, RT, Task, Correct,
                       mu_cost, sd_cost, mu_acc, sd_acc,
                       mu_product, sd_product, Ideals) {
  
  switch     <- c(0, ifelse(Task[-1] != Task[-length(Task)], 1, 0))
  Switch_sum <- sum(switch)
  Repeat_sum <- length(switch) - Switch_sum
  Avg_S      <- mean(RT[switch == 1], na.rm = TRUE)
  Avg_R      <- mean(RT[switch == 0], na.rm = TRUE)
  RT_Cost    <- Avg_S - Avg_R
  Avg_Acc    <- mean(Correct, na.rm = TRUE)
  
  Z_RT_Cost <- -(RT_Cost - mu_cost) / sd_cost
  z_Avg_Acc <- (Avg_Acc  - mu_acc)  / sd_acc
  
  CAD_S_Slow <- compute_cad_slow(switch, RT, Correct)
  CAD_S_Fast <- compute_cad_fast(switch, RT, Correct)
  CAD_R_Slow <- compute_cad_r_slow(switch, RT, Correct)
  CAD_R_Fast <- compute_cad_r_fast(switch, RT, Correct)
  
  CAD_S <- CAD_S_Slow - CAD_S_Fast
  CAD_R <- CAD_R_Slow - CAD_R_Fast
  
  CAD_Combined   <- (Switch_sum * CAD_S + Repeat_sum * CAD_R) / length(RT)
  CAD_Multiplier <- 1 + max(0, CAD_Combined)
  
  Euclidean   <- sqrt((Z_RT_Cost - Ideals)^2 + (z_Avg_Acc - Ideals)^2)
  D_Score     <- abs(z_Avg_Acc - Z_RT_Cost)
  K_Score     <- D_Score * CAD_Multiplier
  Flexibility <- -(Euclidean + K_Score)
  Z_Product   <- (Flexibility - mu_product) / sd_product
  Final_Score <- 5.5 + 1.5 * Z_Product
  
  return(list(
    Switch_sum = Switch_sum, Repeat_sum = Repeat_sum,
    Avg_S = Avg_S, Avg_R = Avg_R, RT_Cost = RT_Cost, Avg_Acc = Avg_Acc,
    Z_RT_Cost = Z_RT_Cost, z_Avg_Acc = z_Avg_Acc,
    CAD_S_Fast = CAD_S_Fast, CAD_S_Slow = CAD_S_Slow,
    CAD_R_Fast = CAD_R_Fast, CAD_R_Slow = CAD_R_Slow,
    CAD_S = CAD_S, CAD_R = CAD_R,
    CAD_Combined = CAD_Combined, CAD_Multiplier = CAD_Multiplier,
    Euclidean = Euclidean, D_Score = D_Score, K_Score = K_Score,
    Flexibility = Flexibility, Z_Product = Z_Product, Final_Score = Final_Score
  ))
}


#=========== Export Function =================
Export_Results <- function(ATS_Score, ID, Name, Type, Date,
                           Department, Division, Excel_Path) {
  
  wb        <- loadWorkbook(Excel_Path)
  ws_p      <- "Participant_Data"
  part_data <- readWorkbook(wb, sheet = ws_p, startRow = 3)
  
  # Add participant row only if ID not already present
  if (!(ID %in% part_data$ID)) {
    new_no   <- ifelse(all(is.na(part_data$No)), 1, max(part_data$No, na.rm = TRUE) + 1)
    new_part <- data.frame(
      No = new_no, ID = ID, Name = Name, Type = Type,
      Date = Date, Department = Department, Division = Division,
      stringsAsFactors = FALSE
    )
    part_data <- rbind(part_data, new_part)
    writeData(wb, sheet = ws_p, x = part_data,
              startRow = 4, startCol = 2, colNames = FALSE)
    cat("  Added participant:", ID, "\n")
  } else {
    cat("  Participant already exists, skipping:", ID, "\n")
  }
  
  # Write scores to ATS sheet
  ws_a              <- "ATS"
  part_data_updated <- readWorkbook(wb, sheet = ws_p, startRow = 3)
  match_row         <- which(part_data_updated$ID == ID)
  
  score_row <- data.frame(
    Switch_sum = ATS_Score$Switch_sum, Repeat_sum = ATS_Score$Repeat_sum,
    Avg_S = ATS_Score$Avg_S, Avg_R = ATS_Score$Avg_R,
    RT_Cost = ATS_Score$RT_Cost, Avg_Acc = ATS_Score$Avg_Acc,
    Z_RT_Cost = ATS_Score$Z_RT_Cost, z_Avg_Acc = ATS_Score$z_Avg_Acc,
    CAD_S_Fast = ATS_Score$CAD_S_Fast, CAD_S_Slow = ATS_Score$CAD_S_Slow,
    CAD_R_Fast = ATS_Score$CAD_R_Fast, CAD_R_Slow = ATS_Score$CAD_R_Slow,
    CAD_S = ATS_Score$CAD_S, CAD_R = ATS_Score$CAD_R,
    CAD_Combined = ATS_Score$CAD_Combined, CAD_Multiplier = ATS_Score$CAD_Multiplier,
    Euclidean = ATS_Score$Euclidean, D_Score = ATS_Score$D_Score,
    K_Score = ATS_Score$K_Score, Flexibility = ATS_Score$Flexibility,
    Z_Product = ATS_Score$Z_Product, Final_Score = ATS_Score$Final_Score,
    stringsAsFactors = FALSE
  )
  
  writeData(wb, sheet = ws_a, x = score_row,
            startRow = 3 + match_row, startCol = 8, colNames = FALSE)
  cat("  Scores written to ATS sheet, row", 3 + match_row, "\n")
  
  saveWorkbook(wb, Excel_Path, overwrite = TRUE)
}


#=========== Batch Processing ================
# Find all CSV files matching the pattern: VANAYA_TB_<Type>_<ID>_<Name>.csv
csv_files <- list.files(
  path    = Path,
  pattern = "^VANAYA_TB_.+_.+_.+\\.csv$",
  full.names = TRUE
)

if (length(csv_files) == 0) {
  cat("No matching CSV files found in:", Path, "\n")
} else {
  cat("Found", length(csv_files), "file(s) to process.\n\n")
  
  for (file in csv_files) {
    
    # Extract the base filename without extension
    base  <- tools::file_path_sans_ext(basename(file))
    parts <- strsplit(base, "_")[[1]]
    
    # Validate: must have at least 5 parts — VANAYA, TB, <Type>, <ID>, <Name>
    if (length(parts) < 5) {
      cat("Skipping (unexpected filename format):", basename(file), "\n")
      next
    }
    
    ID   <- base                            # Full filename without extension
    Type <- parts[3]                        # e.g. PILOT
    # parts[4] is the ID code (e.g. S08)
    # parts[5..end] form the name segment (handles names with underscores)
    Name_raw <- paste(parts[5:length(parts)], collapse = "")
    Name     <- parse_name(Name_raw)
    
    cat("Processing:", basename(file), "\n")
    cat("  ID:", ID, "| Type:", Type, "| Name:", Name, "\n")
    
    # Load and filter data
    New_Data <- tryCatch(read.csv(file), error = function(e) {
      cat("  ERROR reading file:", e$message, "\n"); NULL
    })
    if (is.null(New_Data)) next
    
    ATS_rows <- which(New_Data$trials_4.resp_AST.keys != "" &
                        New_Data$currentTask %in% c("emotion", "gender"))
    
    if (length(ATS_rows) == 0) {
      cat("  WARNING: No valid ATS rows found. Skipping.\n")
      next
    }
    
    RT      <- New_Data$resp_AST.rt[ATS_rows]
    Task    <- New_Data$currentTask[ATS_rows]
    Correct <- New_Data$AST_correct[ATS_rows]
    
    # Score
    ATS_Score <- tryCatch(
      TS_Scoring(New_Data, RT, Task, Correct,
                 mu_cost, sd_cost, mu_acc, sd_acc,
                 mu_product, sd_product, Ideals),
      error = function(e) { cat("  ERROR scoring:", e$message, "\n"); NULL }
    )
    if (is.null(ATS_Score)) next
    
    # Export
    tryCatch(
      Export_Results(ATS_Score, ID, Name, Type, Date,
                     Department, Division, Excel_Path),
      error = function(e) cat("  ERROR exporting:", e$message, "\n")
    )
    
    cat("  Done.\n\n")
  }
  
  cat("Batch processing complete.\n")
}