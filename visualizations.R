plot_weekly_cases <- function(data) {
  
  data <- data[order(data$date), ]
  
  data$moving_avg <- zoo::rollmean(
    data$cases,
    k = 4,
    fill = NA,
    align = "right"
  )
  
  ggplot2::ggplot(
    data,
    ggplot2::aes(x = date)
  ) +
    
    ggplot2::geom_col(
      ggplot2::aes(y = cases),
      fill = "steelblue"
    ) +
    
    ggplot2::geom_line(
      ggplot2::aes(y = moving_avg),
      color = "orange",
      linewidth = 1.2
    ) +
    
    ggplot2::labs(
      title = "Weekly Reported Cases",
      subtitle = "4-week moving average in orange",
      x = "Reporting Date",
      y = "Reported Cases",
      caption = "Source: CDC NNDSS | Provisional data"
    ) +
    
    ggplot2::theme_minimal(base_size = 14)
}
