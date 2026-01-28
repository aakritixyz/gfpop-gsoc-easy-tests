# gfpop Easy Test Visualizations
# ===========================

library(gfpop)

desktop_path <- "~/Desktop"  # change if needed

plotModel <- function(edges, filename){
  states <- unique(c(edges$from, edges$to))
  rules  <- sort(unique(edges$rule))
  
  png(file = file.path(desktop_path, filename), width = 600, height = 600)
  
  plot(
    NA,
    xlim = c(0.5, length(rules) + 0.5),
    ylim = c(0.5, length(states) + 0.5),
    xaxt = "n", yaxt = "n",
    xlab = "Rule ID",
    ylab = "State",
    main = filename
  )
  axis(1, at = seq_along(rules), labels = rules)
  axis(2, at = seq_along(states), labels = states)
  
  # Draw nodes
  for (r in seq_along(rules)) {
    for (s in seq_along(states)) {
      points(r, s, pch = 21, bg = "lightblue", cex = 2)
    }
  }
  
  # Draw edges
  for (i in seq_len(nrow(edges))) {
    x  <- match(edges$rule[i], rules)
    y0 <- match(edges$from[i], states)
    y1 <- match(edges$to[i], states)
    
    if (y0 == y1) {
      arrows(x - 0.1, y0 + 0.1, x + 0.1, y1 + 0.1,
             length = 0.1,
             col = ifelse(edges$type[i] == "std", "red", "black"),
             lwd = 2)
    } else {
      arrows(x, y0, x, y1,
             length = 0.1,
             col = ifelse(edges$type[i] == "std", "red", "black"),
             lwd = 2)
    }
  }
  
  legend("topright", legend = c("null edge", "std edge"),
         col = c("black", "red"), lwd = 2, bty = "n")
  
  dev.off()
}


# ===========================
# Easy Test 1: Basic Graph
# ===========================
edges1 <- data.frame(
  from = c("normal", "normal", "noChange"),
  to   = c("normal", "noChange", "normal"),
  type = c("null", "std", "null"),
  rule = c(1, 1, 1)
)
plotModel(edges1, "easy_test_1_basic.png")


# ===========================
# Easy Test 2: Extended Graph
# ===========================
edges2 <- data.frame(
  from = c("normal", "normal", "noChange", "noChange"),
  to   = c("normal", "noChange", "normal", "noChange"),
  type = c("null", "std", "null", "std"),
  rule = c(1, 1, 2, 2)
)
plotModel(edges2, "easy_test_2_extended.png")


# ===========================
# Easy Test 3: Loop and Switch
# ===========================
edges3 <- data.frame(
  from = c("normal", "normal", "noChange", "loop"),
  to   = c("noChange", "loop", "normal", "loop"),
  type = c("std", "null", "null", "std"),
  rule = c(1, 2, 2, 3)
)
plotModel(edges3, "easy_test_3_loop_switch.png")


# ===========================
# Easy Test 4: Three Rules Graph
# ===========================
edges4 <- data.frame(
  from = c("normal", "noChange", "up", "down"),
  to   = c("noChange", "up", "down", "normal"),
  type = c("std","null","std","null"),
  rule = c(1,2,2,3)
)
plotModel(edges4, "easy_test_4_three_rules.png")


# ===========================
# Easy Test 5: Full Mini Graph
# ===========================
edges5 <- data.frame(
  from = c("normal","noChange","up","down","loop"),
  to   = c("noChange","up","down","normal","loop"),
  type = c("std","null","std","null","std"),
  rule = c(1,1,2,2,3)
)
plotModel(edges5, "easy_test_5_full_mini.png")