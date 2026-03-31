# =====================================
# SETUP
# =====================================
library(png)
library(dplyr)

# folder with images
img_files <- list.files(
  path = "C:/Users/casan/Dropbox/SB_DATA_LONG/2020_at_06_30",
  pattern = "\\.png$",
  full.names = TRUE
)

# =====================================
# LOAD STATIC DATA (ONCE)
# =====================================
nodes <- read.table("NODE_LIST.txt", header = FALSE)
colnames(nodes) <- c("ID", "X", "Y")
nodes$ID <- as.numeric(nodes$ID)

branches <- read.csv("BRANCH_LIST.txt", header = FALSE, stringsAsFactors = FALSE)
colnames(branches) <- c("N1", "N2", "X1", "Y1", "DateTime2", "X2", "Y2")

# force numeric
branches$X1 <- as.numeric(branches$X1)
branches$Y1 <- as.numeric(branches$Y1)
branches$X2 <- as.numeric(branches$X2)
branches$Y2 <- as.numeric(branches$Y2)

# =====================================
# SIMPLE NETWORK PLOT (RAW COORDS)
# =====================================

plot(branches$X1, branches$Y1,
     type = "n",
     xlab = "X", ylab = "Y",
     main = "Raw Network (Nodes + Branches)")

# draw branches
segments(
  x0 = branches$X1, y0 = branches$Y1,
  x1 = branches$X2, y1 = branches$Y2,
  col = "blue", lwd = 1
)

# draw nodes
points(nodes$X, nodes$Y,
       col = "red", pch = 19, cex = 0.6)

# =====================================
# EXTRACT DATETIME FROM FILENAME
# =====================================
get_datetime <- function(filename) {
  base <- basename(filename)
  dt <- sub(".*_(\\d{2}_\\d{2}_\\d{2}__\\d{2}_\\d{2}).*", "\\1", base)
  as.POSIXct(dt, format = "%m_%d_%y__%H_%M")
}

# =====================================
# FAST COLOR CLASSIFICATION (NO KMEANS)
# =====================================
build_CCC_fast <- function(img) {
  
  r <- img[,,1]
  g <- img[,,2]
  b <- img[,,3]
  
  CCC <- matrix(5, nrow = nrow(r), ncol = ncol(r))  # default gray
  
  CCC[r > 0.6 & g < 0.3 & b < 0.3] <- 1  # heavy
  CCC[r > 0.5 & g < 0.5 & b < 0.5] <- 2  # moderate-heavy
  CCC[r > 0.7 & g > 0.3 & g < 0.7 & b < 0.5] <- 3  # moderate
  CCC[g > 0.5 & r < 0.5 & b < 0.5] <- 4  # free-flow
  
  return(CCC)
}

# =====================================
# BRANCH CCC FUNCTION (UNCHANGED)
# =====================================
get_branch_ccc <- function(branches, CCC) {
  
  results <- rep(5, nrow(branches))
  
  for (i in 1:nrow(branches)) {
    
    X1 <- branches$X1[i]
    Y1 <- branches$Y1[i]
    X2 <- branches$X2[i]
    Y2 <- branches$Y2[i]
    
    if (any(is.na(c(X1,Y1,X2,Y2)))) {
      results[i] <- 5
      next
    }
    
    dX <- X2 - X1
    dY <- Y2 - Y1
    
    if (abs(dX) > abs(dY)) {
      X_seq <- seq(round(min(X1,X2)), round(max(X1,X2)))
      Y_seq <- round(Y1 + dY/dX * (X_seq - X1))
    } else {
      Y_seq <- seq(round(min(Y1,Y2)), round(max(Y1,Y2)))
      X_seq <- round(X1 + dX/dY * (Y_seq - Y1))
    }
    
    valid <- X_seq >= 1 & X_seq <= nrow(CCC) &
      Y_seq >= 1 & Y_seq <= ncol(CCC)
    
    if (!any(valid)) {
      results[i] <- 5
      next
    }
    
    vals <- CCC[cbind(X_seq[valid], Y_seq[valid])]
    colored <- vals[vals != 5]
    
    if (length(colored) > 0) {
      results[i] <- as.numeric(names(sort(table(colored), decreasing = TRUE))[1])
    } else {
      results[i] <- 5
    }
  }
  
  return(results)
}

# =====================================
# MAIN PROCESS FUNCTION
# =====================================
process_image <- function(img_path, nodes, branches) {
  
  # load image
  img <- readPNG(img_path)
  img_height <- dim(img)[1]
  
  # adjust nodes
  nodes2 <- nodes
  nodes2$Y <- img_height - nodes2$Y
  
  dx <- 275
  dy <- -400
  nodes2 <- nodes2 %>% mutate(X = X + dx, Y = Y + dy)
  
  # build CCC (FAST)
  CCC <- build_CCC_fast(img)
  
  # compute branch CCC
  branch_ccc <- get_branch_ccc(branches, CCC)
  
  out <- branches
  out$CCC <- branch_ccc
  out$ImageTime <- get_datetime(img_path)
  
  return(out)
}

# =====================================
# LOOP THROUGH ALL IMAGES
# =====================================
results_list <- lapply(img_files, function(f) {
  cat("Processing:", f, "\n")
  process_image(f, nodes, branches)
})

final_df <- bind_rows(results_list)

# =====================================
# SAVE OUTPUT
# =====================================
write.csv(final_df, "all_images_ccc.csv", row.names = FALSE)

# quick check
table(final_df$CCC)