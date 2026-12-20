pilot_charts <- function(laps, stints, directory) {
  colours <- c(SOFT = "#D54E49", HARD = "#6485A1")
  draw_strategy <- function() {
    png(file.path(directory, "Bahrain_2024_stints.png"), width = 1450, height = 1000, res = 145)
    on.exit(dev.off())
    par(mar = c(4, 5, 4, 1), las = 1, fg = "#334252", col.axis = "#334252")
    by_finish <- unique(laps[order(laps$finish_position), c("driver", "driver_number")])
    plot.new()
    plot.window(xlim = c(0.5, 57.5), ylim = c(0.5, 20.7), xaxs = "i", yaxs = "i")
    axis(1, at = c(1, 10, 20, 30, 40, 50, 57))
    axis(2, at = 20:1, labels = by_finish$driver, tick = FALSE)
    y <- 21 - match(stints$driver_number, by_finish$driver_number)
    rect(stints$lap_start - 0.5, y - 0.33, stints$lap_end + 0.5, y + 0.33,
         col = colours[stints$compound], border = "white")
    title(main = "Bahrain 2024  |  Observed tyre strategies", adj = 0, line = 2)
    mtext("Drivers in finishing order   /   White divisions mark tyre changes", 3, adj = 0, line = 0.55)
    legend("topright", inset = c(0, -0.07), xpd = NA, horiz = TRUE, bty = "n",
           legend = c("Soft", "Hard"), fill = colours, cex = 0.85)
    mtext("Race lap", 1, line = 2.5)
  }
  draw_strategy()
  png(file.path(directory, "Bahrain_2024_podium_pace.png"), width = 1450, height = 1050, res = 145)
  on.exit(dev.off())
  par(mfrow = c(3, 1), mar = c(2.2, 4.5, 2.4, 1), oma = c(2, 0, 3.4, 0), las = 1)
  top <- subset(laps, finish_position <= 3L & pace_sample)
  limits <- range(top$lap_duration)
  for (pos in 1:3) {
    d <- subset(top, finish_position == pos)
    plot(NA, xlim = c(1, 57), ylim = limits, xlab = "", ylab = "Seconds", bty = "l")
    abline(h = pretty(limits), col = "#E8EDF1")
    pit_laps <- laps$lap_number[laps$finish_position == pos & laps$pit_in]
    abline(v = pit_laps + 0.5, lty = 3, col = "#808080")
    points(d$lap_number, d$lap_duration, pch = 19, cex = 0.75, col = colours[d$compound])
    title(main = paste("P", pos, "  ", d$driver[1], sep = ""), adj = 0, cex.main = 0.95)
  }
  mtext("Bahrain 2024  |  Lap times of the podium finishers", 3, outer = TRUE,
        adj = 0.06, font = 2, line = 1.65)
  mtext("Red = soft     Blue = hard     Dotted lines = pit stops     Filtered laps omitted",
        3, outer = TRUE, adj = 0.06, line = 0.2, cex = 0.86)
  mtext("Race lap", 1, outer = TRUE)
}
