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
      aes(y = cases),
      fill = "steelblue"
    ) +
    
    ggplot2::geom_line(
      aes(y = moving_avg),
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


plot_cumulative_cases <- function(data) {
  
  ggplot2::ggplot(
    data,
    aes(
      x = date,
      y = cumulative_cases
    )
  ) +
    ggplot2::geom_line(
      color = "steelblue",
      linewidth = 1.2
    ) +
    ggplot2::labs(
      title = "Cumulative Reported Cases",
      x = "Reporting Date",
      y = "Year-to-Date Cases",
      caption = "Source: CDC NNDSS"
    ) +
    ggplot2::theme_minimal()
}


#Poisson visualizations
plot_poisson_trend <- function(data, model) {
  
  data <- data[order(data$date), ]
  
  data$t <- as.numeric(
    data$date - min(data$date)
  ) / 7
  
  prediction <- predict(
    model,
    newdata = data,
    type = "link",
    se.fit = TRUE
  )
  
  data$expected <- exp(prediction$fit)
  
  data$lower <- exp(
    prediction$fit - 1.96 * prediction$se.fit
  )
  
  data$upper <- exp(
    prediction$fit + 1.96 * prediction$se.fit
  )
  
  ggplot2::ggplot(
    data,
    ggplot2::aes(x = date)
  ) +
    
    ggplot2::geom_ribbon(
      aes(
        ymin = lower,
        ymax = upper
      ),
      fill = "orange",
      alpha = 0.2
    ) +
    
    ggplot2::geom_point(
      aes(y = cases),
      color = "steelblue",
      size = 2
    ) +
    
    ggplot2::geom_line(
      aes(y = expected),
      color = "darkorange",
      linewidth = 1.2
    ) +
    
    ggplot2::labs(
      title = "Statistical Disease Trend",
      subtitle = "Poisson regression with 95% confidence band",
      x = "Reporting Week",
      y = "Reported Cases",
      caption = "Source: CDC NNDSS"
    ) +
    
    ggplot2::theme_minimal()
}

#anomalies
plot_anomalies <- function(data) {
  
  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = week,
      y = residual,
      color = anomaly
    )
  ) +
    ggplot2::geom_hline(
      yintercept = 0
    ) +
    ggplot2::geom_hline(
      yintercept = c(-2, 2),
      linetype = "dashed",
      color = "red"
    ) +
    ggplot2::geom_point(size = 3) +
    ggplot2::scale_color_manual(
      values = c(
        "FALSE" = "steelblue",
        "TRUE" = "red"
      )
    ) +
    ggplot2::labs(
      title = "Surveillance Anomaly Detection",
      subtitle = "Dispersion-adjusted residuals",
      x = "Reporting Week",
      y = "Adjusted Pearson Residual"
    ) +
    ggplot2::theme_minimal()
}
