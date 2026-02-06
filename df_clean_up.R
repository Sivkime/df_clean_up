# Remove empty column----
rm_empty_col <- function(df) {
  df[, colSums(!(is.na(df) | df == "")) > 0, drop = FALSE]
}

# Cleaning loop----
df_names <- ls()

for (nm in df_names) {
  obj <- get(nm)
  
  if (is.data.frame(obj)) { # check if it is a data frame
    
    # Remove completely empty data frames
    if (nrow(obj) == 0 && ncol(obj) == 0) {
      rm(list = nm)
      next
    }
    
    # Otherwise clean empty columns
    assign(nm, rm_empty_col(obj))
  }
}
