# ============================================================================
# 文件: 04_visualization_diagnostics.R
# 功能: MCMC诊断和结果可视化
# ============================================================================

# 加载可视化包
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  ggplot2, plotly, gridExtra, viridis, RColorBrewer,
  bayesplot, ggmcmc, qgraph, igraph, network, sna,
  corrplot, heatmaply, reshape2, scales, ggpubr,
  patchwork, DiagrammeR, visNetwork, threejs
)

# ============================================================================
# MCMC收敛诊断可视化
# ============================================================================

plot_mcmc_convergence <- function(model_result, 
                                  type = "all",
                                  output_file = NULL,
                                  width = 12,
                                  height = 8) {
  
  # 检查模型结果
  if (!inherits(model_result, "bqvar_result")) {
    stop("输入必须是bqvar_result对象")
  }
  
  # 提取诊断信息
  if (is.null(model_result$convergence_diagnostics)) {
    warning("模型结果中没有收敛诊断信息")
    return(NULL)
  }
  
  # 根据类型选择绘图
  if (type == "trace") {
    p <- plot_trace_diagnostics(model_result)
  } else if (type == "density") {
    p <- plot_density_diagnostics(model_result)
  } else if (type == "autocorr") {
    p <- plot_autocorrelation_diagnostics(model_result)
  } else if (type == "rhat") {
    p <- plot_rhat_diagnostics(model_result)
  } else if (type == "all") {
    p <- plot_comprehensive_diagnostics(model_result)
  } else {
    stop("type必须是: 'trace', 'density', 'autocorr', 'rhat', 或 'all'")
  }
  
  # 保存图形
  if (!is.null(output_file)) {
    ggsave(output_file, p, width = width, height = height, dpi = 300)
    cat(sprintf("图形已保存至: %s\n", output_file))
  }
  
  return(p)
}

# 迹图诊断
plot_trace_diagnostics <- function(model_result) {
  
  # 提取样本
  samples <- model_result$posterior_samples
  
  # 创建迹图
  trace_plots <- list()
  
  # sigma2迹图
  if (!is.null(samples$sigma2_samples)) {
    df_sigma2 <- data.frame(
      iteration = 1:length(samples$sigma2_samples),
      value = samples$sigma2_samples,
      parameter = "sigma2"
    )
    
    trace_plots$sigma2 <- ggplot(df_sigma2, aes(x = iteration, y = value)) +
      geom_line(color = "steelblue", alpha = 0.7) +
      labs(title = "Trace Plot: sigma2",
           x = "Iteration",
           y = "Value") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
  }
  
  # kappa迹图
  if (!is.null(samples$kappa_samples)) {
    df_kappa <- data.frame(
      iteration = 1:length(samples$kappa_samples),
      value = samples$kappa_samples,
      parameter = "kappa"
    )
    
    trace_plots$kappa <- ggplot(df_kappa, aes(x = iteration, y = value)) +
      geom_line(color = "darkgreen", alpha = 0.7) +
      labs(title = "Trace Plot: kappa",
           x = "Iteration",
           y = "Value") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
  }
  
  # 有效秩迹图
  if (!is.null(samples$effective_rank_samples)) {
    df_rank <- data.frame(
      iteration = 1:length(samples$effective_rank_samples),
      value = samples$effective_rank_samples,
      parameter = "effective_rank"
    )
    
    trace_plots$rank <- ggplot(df_rank, aes(x = iteration, y = value)) +
      geom_line(color = "purple", alpha = 0.7) +
      labs(title = "Trace Plot: Effective Rank",
           x = "Iteration",
           y = "Value") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
  }
  
  # 组合图形
  if (length(trace_plots) > 0) {
    p <- do.call(grid.arrange, c(trace_plots, ncol = 2))
    return(p)
  } else {
    warning("没有可用的迹图数据")
    return(NULL)
  }
}

# 密度图诊断
plot_density_diagnostics <- function(model_result) {
  
  samples <- model_result$posterior_samples
  
  density_plots <- list()
  
  # 后验密度图
  if (!is.null(samples$sigma2_samples)) {
    density_plots$sigma2 <- ggplot(data.frame(value = samples$sigma2_samples), 
                                   aes(x = value)) +
      geom_density(fill = "steelblue", alpha = 0.6) +
      geom_vline(aes(xintercept = mean(value)), 
                 color = "red", linetype = "dashed") +
      labs(title = "Posterior Density: sigma2",
           x = "Value",
           y = "Density") +
      theme_minimal()
  }
  
  if (!is.null(samples$kappa_samples)) {
    density_plots$kappa <- ggplot(data.frame(value = samples$kappa_samples), 
                                  aes(x = value)) +
      geom_density(fill = "darkgreen", alpha = 0.6) +
      geom_vline(aes(xintercept = mean(value)), 
                 color = "red", linetype = "dashed") +
      labs(title = "Posterior Density: kappa",
           x = "Value",
           y = "Density") +
      theme_minimal()
  }
  
  if (!is.null(samples$log_likelihood_samples)) {
    density_plots$loglik <- ggplot(data.frame(value = samples$log_likelihood_samples), 
                                   aes(x = value)) +
      geom_density(fill = "orange", alpha = 0.6) +
      geom_vline(aes(xintercept = mean(value)), 
                 color = "red", linetype = "dashed") +
      labs(title = "Posterior Density: Log-Likelihood",
           x = "Value",
           y = "Density") +
      theme_minimal()
  }
  
  if (length(density_plots) > 0) {
    p <- do.call(grid.arrange, c(density_plots, ncol = 2))
    return(p)
  }
  
  return(NULL)
}

# R-hat诊断图
plot_rhat_diagnostics <- function(model_result) {
  
  if (is.null(model_result$convergence_diagnostics)) {
    warning("没有收敛诊断信息")
    return(NULL)
  }
  
  # 提取R-hat值
  rhat_values <- c()
  param_names <- c()
  
  diag_info <- model_result$convergence_diagnostics
  
  for (param in names(diag_info)) {
    if (param != "overall_convergence" && !is.null(diag_info[[param]]$rhat)) {
      rhat_values <- c(rhat_values, diag_info[[param]]$rhat)
      param_names <- c(param_names, param)
    }
  }
  
  if (length(rhat_values) == 0) {
    warning("没有可用的R-hat值")
    return(NULL)
  }
  
  # 创建R-hat图
  df_rhat <- data.frame(
    parameter = factor(param_names, levels = param_names),
    rhat = rhat_values
  )
  
  p <- ggplot(df_rhat, aes(x = parameter, y = rhat, fill = rhat < 1.1)) +
    geom_bar(stat = "identity", alpha = 0.8) +
    geom_hline(yintercept = 1.1, color = "red", linetype = "dashed", size = 1) +
    geom_hline(yintercept = 1.0, color = "green", linetype = "dashed", size = 0.5) +
    scale_fill_manual(values = c("TRUE" = "darkgreen", "FALSE" = "red"),
                      name = "Converged (< 1.1)") +
    labs(title = "Gelman-Rubin R-hat Diagnostics",
         subtitle = "Red line: threshold = 1.1",
         x = "Parameter",
         y = "R-hat") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          plot.title = element_text(hjust = 0.5),
          plot.subtitle = element_text(hjust = 0.5)) +
    coord_cartesian(ylim = c(0.95, max(1.2, max(rhat_values) * 1.1)))
  
  return(p)
}

# 综合诊断图
plot_comprehensive_diagnostics <- function(model_result) {
  
  # 创建诊断面板
  p1 <- plot_trace_diagnostics(model_result)
  p2 <- plot_density_diagnostics(model_result)
  p3 <- plot_rhat_diagnostics(model_result)
  
  # 组合图形
  plots <- list(p1, p2, p3)
  plots <- plots[!sapply(plots, is.null)]
  
  if (length(plots) > 0) {
    # 使用patchwork组合
    if (require(patchwork)) {
      combined_plot <- wrap_plots(plots, ncol = 1) +
        plot_annotation(
          title = "Comprehensive MCMC Diagnostics",
          subtitle = sprintf("Model: τ = %.2f, N = %d", 
                             model_result$model_info$tau,
                             model_result$model_info$N),
          theme = theme(plot.title = element_text(hjust = 0.5, size = 16),
                        plot.subtitle = element_text(hjust = 0.5, size = 12))
        )
      return(combined_plot)
    } else {
      # 回退到grid.arrange
      do.call(grid.arrange, c(plots, ncol = 1))
    }
  }
  
  return(NULL)
}

# ============================================================================
# 网络可视化
# ============================================================================

plot_risk_network <- function(connectivity_result,
                              asset_names = NULL,
                              layout = "spring",
                              threshold = 0.05,
                              node_size = "degree",
                              edge_width = "weight",
                              interactive = FALSE,
                              title = NULL) {
  
  # 提取连通性矩阵
  C <- connectivity_result$pairwise_connectedness
  
  N <- nrow(C)
  
  # 设置资产名称
  if (is.null(asset_names)) {
    asset_names <- colnames(C)
    if (is.null(asset_names)) {
      asset_names <- paste0("A", 1:N)
    }
  }
  
  colnames(C) <- rownames(C) <- asset_names
  
  # 应用阈值
  C_thresh <- C
  C_thresh[abs(C_thresh) < threshold] <- 0
  diag(C_thresh) <- 0
  
  # 计算节点属性
  node_metrics <- compute_node_metrics(C_thresh)
  
  # 静态网络图
  if (!interactive) {
    
    # 使用qgraph创建专业网络图
    if (require(qgraph)) {
      
      # 节点颜色基于净溢出
      node_colors <- color_by_metric(node_metrics$net_spillover)
      
      # 边颜色基于方向
      edge_colors <- ifelse(C_thresh > 0, "red", "blue")
      
      # 创建网络图
      qgraph_obj <- qgraph(C_thresh,
                           layout = layout,
                           labels = asset_names,
                           nodeNames = asset_names,
                           vsize = node_metrics$out_degree * 3 + 5,
                           edge.color = edge_colors,
                           color = node_colors,
                           title = if (!is.null(title)) title else 
                             sprintf("Risk Spillover Network (τ = %.2f)", 
                                     connectivity_result$settings$tau),
                           mar = c(5, 5, 5, 5),
                           edge.labels = FALSE,
                           arrows = TRUE,
                           fade = FALSE,
                           legend = TRUE,
                           bg = "white",
                           theme = "classic")
      
      return(qgraph_obj)
      
    } else {
      # 使用igraph作为备选
      return(plot_igraph_network(C_thresh, asset_names, node_metrics, title))
    }
    
  } else {
    # 交互式网络图
    return(plot_interactive_network(C_thresh, asset_names, node_metrics, title))
  }
}

# 计算节点度量
compute_node_metrics <- function(C) {
  N <- nrow(C)
  
  # 出度（TO）
  out_degree <- colSums(C > 0) - diag(C > 0)
  
  # 入度（FROM）
  in_degree <- rowSums(C > 0) - diag(C > 0)
  
  # 总连接强度
  out_strength <- colSums(C) - diag(C)
  in_strength <- rowSums(C) - diag(C)
  
  # 净溢出
  net_spillover <- out_strength - in_strength
  
  # 中介中心性（简化）
  betweenness <- rep(0, N)  # 实际计算需要完整图
  
  return(data.frame(
    out_degree = out_degree,
    in_degree = in_degree,
    out_strength = out_strength,
    in_strength = in_strength,
    net_spillover = net_spillover,
    betweenness = betweenness
  ))
}

# 基于度量值的颜色映射
color_by_metric <- function(values, palette = "RdYlBu") {
  # 归一化到[0,1]
  normalized <- (values - min(values)) / (max(values) - min(values) + 1e-8)
  
  # 使用viridis或RColorBrewer
  if (palette == "viridis") {
    colors <- viridis::viridis(100)[as.integer(normalized * 99) + 1]
  } else if (palette == "RdYlBu") {
    colors <- colorRampPalette(RColorBrewer::brewer.pal(11, "RdYlBu"))(100)
    colors <- colors[as.integer(normalized * 99) + 1]
  } else {
    # 默认：红蓝渐变
    colors <- colorRampPalette(c("blue", "white", "red"))(100)
    colors <- colors[as.integer(normalized * 99) + 1]
  }
  
  return(colors)
}

# igraph网络图
plot_igraph_network <- function(C, asset_names, node_metrics, title) {
  if (!require(igraph)) {
    warning("需要安装igraph包")
    return(NULL)
  }
  
  # 创建igraph对象
  g <- graph_from_adjacency_matrix(C, 
                                   mode = "directed",
                                   weighted = TRUE,
                                   diag = FALSE)
  
  # 设置顶点属性
  V(g)$name <- asset_names
  V(g)$size <- node_metrics$out_strength * 10 + 10
  V(g)$color <- color_by_metric(node_metrics$net_spillover)
  V(g)$label.color <- "black"
  V(g)$label.cex <- 0.8
  
  # 设置边属性
  E(g)$width <- abs(E(g)$weight) * 5
  E(g)$color <- ifelse(E(g)$weight > 0, "red", "blue")
  E(g)$arrow.size <- 0.5
  
  # 绘制图形
  plot(g,
       layout = layout_with_fr(g),
       main = title,
       vertex.frame.color = "white")
  
  # 添加图例
  legend("bottomright",
         legend = c("Positive spillover", "Negative spillover"),
         col = c("red", "blue"),
         lty = 1,
         lwd = 2,
         bty = "n")
  
  return(g)
}

# 交互式网络图
plot_interactive_network <- function(C, asset_names, node_metrics, title) {
  if (!require(visNetwork)) {
    warning("需要安装visNetwork包")
    return(plot_igraph_network(C, asset_names, node_metrics, title))
  }
  
  # 创建节点数据框
  nodes <- data.frame(
    id = 1:length(asset_names),
    label = asset_names,
    title = paste0("<b>", asset_names, "</b><br>",
                   "TO: ", round(node_metrics$out_strength, 3), "<br>",
                   "FROM: ", round(node_metrics$in_strength, 3), "<br>",
                   "NET: ", round(node_metrics$net_spillover, 3)),
    value = node_metrics$out_strength * 10,
    color = list(
      background = color_by_metric(node_metrics$net_spillover),
      border = "black",
      highlight = list(background = "yellow", border = "black")
    ),
    font = list(size = 20),
    shape = "dot"
  )
  
  # 创建边数据框
  edges <- data.frame()
  for (i in 1:nrow(C)) {
    for (j in 1:ncol(C)) {
      if (i != j && abs(C[i, j]) > 0) {
        edges <- rbind(edges, data.frame(
          from = i,
          to = j,
          value = abs(C[i, j]) * 5,
          title = sprintf("Spillover: %.4f", C[i, j]),
          color = ifelse(C[i, j] > 0, "red", "blue"),
          arrows = "to"
        ))
      }
    }
  }
  
  # 创建交互式网络
  vis_network <- visNetwork(nodes, edges, main = title) %>%
    visOptions(highlightNearest = list(enabled = TRUE, degree = 1, hover = TRUE),
               nodesIdSelection = TRUE) %>%
    visPhysics(stabilization = TRUE) %>%
    visInteraction(navigationButtons = TRUE,
                   dragNodes = TRUE,
                   dragView = TRUE,
                   zoomView = TRUE)
  
  return(vis_network)
}

# ============================================================================
# 连通性热图
# ============================================================================

plot_connectivity_heatmap <- function(connectivity_result,
                                      asset_names = NULL,
                                      cluster = TRUE,
                                      show_values = FALSE,
                                      title = NULL) {
  
  C <- connectivity_result$pairwise_connectedness
  N <- nrow(C)
  
  if (is.null(asset_names)) {
    asset_names <- colnames(C)
    if (is.null(asset_names)) {
      asset_names <- paste0("Asset_", 1:N)
    }
  }
  
  colnames(C) <- rownames(C) <- asset_names
  
  # 转换为长格式用于ggplot2
  C_melt <- melt(C)
  colnames(C_melt) <- c("From", "To", "Value")
  
  # 创建热图
  p <- ggplot(C_melt, aes(x = To, y = From, fill = Value)) +
    geom_tile(color = "white", size = 0.5) +
    scale_fill_gradient2(low = "blue", 
                         mid = "white", 
                         high = "red",
                         midpoint = 0,
                         limits = c(-max(abs(C)), max(abs(C))),
                         name = "Connectedness") +
    labs(title = if (!is.null(title)) title else 
      sprintf("Pairwise Connectedness Matrix (τ = %.2f)", 
              connectivity_result$settings$tau),
      x = "To (Shock Receiver)",
      y = "From (Shock Transmitter)") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          plot.title = element_text(hjust = 0.5),
          panel.grid = element_blank()) +
    coord_fixed()
  
  # 添加数值标签
  if (show_values) {
    p <- p + geom_text(aes(label = sprintf("%.3f", Value)), 
                       size = 3, color = "black")
  }
  
  # 应用聚类（如果请求）
  if (cluster && N > 2) {
    # 使用层次聚类重新排序
    hc <- hclust(dist(C))
    row_order <- hc$order
    col_order <- hclust(dist(t(C)))$order
    
    C_melt$From <- factor(C_melt$From, levels = asset_names[row_order])
    C_melt$To <- factor(C_melt$To, levels = asset_names[col_order])
    
    p <- ggplot(C_melt, aes(x = To, y = From, fill = Value)) +
      geom_tile(color = "white", size = 0.5) +
      scale_fill_gradient2(low = "blue", mid = "white", high = "red",
                           midpoint = 0, name = "Connectedness") +
      labs(title = paste(if (!is.null(title)) title else 
        "Pairwise Connectedness Matrix",
        "(Clustered)"),
        x = "To", y = "From") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            plot.title = element_text(hjust = 0.5))
  }
  
  return(p)
}

# ============================================================================
# 时间序列连通性图
# ============================================================================

plot_dynamic_connectedness <- function(rolling_results,
                                       tau_value = 0.95,
                                       shock_type = "combined",
                                       smooth = TRUE,
                                       crisis_periods = NULL,
                                       title = NULL) {
  
  # 提取时间序列数据
  if (!"ts_connectedness" %in% names(rolling_results)) {
    stop("rolling_results必须包含ts_connectedness")
  }
  
  ts_data <- rolling_results$ts_connectedness
  
  # 找到对应的索引
  tau_idx <- which(as.numeric(dimnames(ts_data)$tau) == tau_value)
  shock_idx <- which(dimnames(ts_data)$shock == shock_type)
  
  if (length(tau_idx) == 0 || length(shock_idx) == 0) {
    stop(sprintf("未找到 τ=%.2f 或 shock_type='%s' 的数据", 
                 tau_value, shock_type))
  }
  
  # 提取时间序列
  connectivity_ts <- ts_data[, tau_idx, shock_idx]
  n_windows <- length(connectivity_ts)
  
  # 创建数据框
  df <- data.frame(
    Window = 1:n_windows,
    Connectedness = connectivity_ts
  )
  
  # 如果有日期信息，添加
  if (!is.null(rolling_results$dates) && 
      length(rolling_results$dates) == n_windows) {
    df$Date <- rolling_results$dates
    x_var <- "Date"
    x_lab <- "Date"
  } else {
    x_var <- "Window"
    x_lab <- "Rolling Window"
  }
  
  # 创建基础图形
  p <- ggplot(df, aes_string(x = x_var, y = "Connectedness")) +
    geom_line(color = "steelblue", size = 1, alpha = 0.7) +
    geom_point(color = "steelblue", size = 1.5) +
    geom_hline(yintercept = mean(df$Connectedness, na.rm = TRUE),
               color = "red", linetype = "dashed", size = 1) +
    labs(title = if (!is.null(title)) title else 
      sprintf("Dynamic Total Connectedness\nτ = %.2f, %s shocks",
              tau_value, shock_type),
      x = x_lab,
      y = "Total Connectedness") +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5, size = 14),
          axis.title = element_text(size = 12),
          axis.text = element_text(size = 10),
          panel.grid.minor = element_blank())
  
  # 添加平滑曲线
  if (smooth) {
    p <- p + geom_smooth(method = "loess", 
                         se = FALSE, 
                         color = "darkorange", 
                         size = 1.2,
                         alpha = 0.3)
  }
  
  # 添加危机期间阴影
  if (!is.null(crisis_periods)) {
    for (crisis in crisis_periods) {
      if (x_var == "Date") {
        crisis_xmin <- as.Date(crisis$start)
        crisis_xmax <- as.Date(crisis$end)
      } else {
        crisis_xmin <- crisis$start_window
        crisis_xmax <- crisis$end_window
      }
      
      p <- p + annotate("rect",
                        xmin = crisis_xmin,
                        xmax = crisis_xmax,
                        ymin = -Inf,
                        ymax = Inf,
                        alpha = 0.2,
                        fill = "red")
    }
  }
  
  # 添加统计摘要
  stats_text <- sprintf(
    "Mean: %.3f | SD: %.3f | Max: %.3f | Min: %.3f",
    mean(df$Connectedness, na.rm = TRUE),
    sd(df$Connectedness, na.rm = TRUE),
    max(df$Connectedness, na.rm = TRUE),
    min(df$Connectedness, na.rm = TRUE)
  )
  
  p <- p + labs(caption = stats_text) +
    theme(plot.caption = element_text(hjust = 0, size = 9, color = "gray40"))
  
  return(p)
}

# ============================================================================
# 分位数依赖的曲面图
# ============================================================================

plot_quantile_surface <- function(batch_results,
                                  shock_type = "combined",
                                  interactive = FALSE,
                                  title = NULL) {
  
  # 提取TCI矩阵
  tci_matrix <- batch_results$summary$TCI_matrix
  
  if (is.null(tci_matrix)) {
    stop("batch_results必须包含TCI矩阵")
  }
  
  # 提取分位数和冲击类型
  tau_values <- as.numeric(gsub("tau_", "", rownames(tci_matrix)))
  shock_types <- colnames(tci_matrix)
  
  if (!shock_type %in% shock_types) {
    stop(sprintf("shock_type必须是: %s", paste(shock_types, collapse = ", ")))
  }
  
  # 准备曲面数据
  surface_data <- tci_matrix[, shock_type, drop = FALSE]
  
  # 创建数据框
  df_surface <- data.frame(
    tau = rep(tau_values, each = 1),
    tci = as.vector(surface_data)
  )
  
  if (interactive && require(plotly)) {
    # 交互式曲面图
    fig <- plot_ly(
      x = tau_values,
      y = df_surface$tci,
      type = 'scatter',
      mode = 'lines+markers',
      line = list(color = 'rgb(231, 99, 250)', width = 3),
      marker = list(size = 8, color = 'rgb(158, 1, 66)'),
      name = shock_type
    )
    
    fig <- fig %>% layout(
      title = if (!is.null(title)) title else 
        sprintf("Connectedness across Quantiles\n%s Shocks", shock_type),
      xaxis = list(title = "Quantile τ"),
      yaxis = list(title = "Total Connectedness"),
      hovermode = 'closest'
    )
    
    return(fig)
    
  } else {
    # 静态图形
    p <- ggplot(df_surface, aes(x = tau, y = tci)) +
      geom_line(color = "steelblue", size = 1.5) +
      geom_point(color = "steelblue", size = 3) +
      geom_area(fill = "steelblue", alpha = 0.3) +
      labs(title = if (!is.null(title)) title else 
        sprintf("Quantile Dependence of Connectedness\n%s Shocks", shock_type),
        x = "Quantile τ",
        y = "Total Connectedness Index") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5, size = 14),
            axis.title = element_text(size = 12),
            panel.grid.minor = element_blank()) +
      scale_x_continuous(breaks = tau_values,
                         labels = sprintf("%.2f", tau_values))
    
    return(p)
  }
}

# ============================================================================
# 文件: 04_visualization_diagnostics.R (续)
# ============================================================================

generate_diagnostic_report <- function(diagnostics, 
                                       output_file = "mcmc_diagnostics.html",
                                       title = "MCMC Convergence Diagnostics") {
  
  if (!require(rmarkdown)) {
    warning("需要安装rmarkdown包来生成HTML报告")
    return(NULL)
  }
  
  # 创建临时Rmd文件
  temp_rmd <- tempfile(fileext = ".Rmd")
  
  rmd_content <- sprintf('
---
title: "%s"
output: 
  html_document:
    toc: true
    toc_float: true
    theme: cosmo
    code_folding: show
date: "%s"
---

#```{r setup, include=FALSE}
knitr::opts_chunk$set(
  echo = FALSE, 
  warning = FALSE, 
  message = FALSE,
  fig.width = 10,
  fig.height = 6,
  fig.align = "center"
)
library(ggplot2)
library(bayesplot)
library(coda)
library(knitr)
library(DT)
<style> .main-container { max-width: 1200px; } .alert-success { background-color: #d4edda; border-color: #c3e6cb; color: #155724; padding: 10px; border-radius: 5px; margin: 10px 0; } .alert-warning { background-color: #fff3cd; border-color: #ffeaa7; color: #856404; padding: 10px; border-radius: 5px; margin: 10px 0; } .alert-danger { background-color: #f8d7da; border-color: #f5c6cb; color: #721c24; padding: 10px; border-radius: 5px; margin: 10px 0; } .parameter-card { border: 1px solid #ddd; border-radius: 8px; padding: 15px; margin: 10px 0; background-color: #f9f9f9; } </style>
%s

Ando (2024) Bayesian Nuclear Norm QVAR - MCMC Convergence Diagnostics

Report generated: r Sys.time()

1. Executive Summary

{r
# 提取整体收敛状态
overall_converged <- if (!is.null(diagnostics$overall_convergence)) {
  diagnostics$overall_convergence
} else {
  NA
}

# 计算参数级统计
param_stats <- list()
for (param in names(diagnostics)) {
  if (param != "overall_convergence") {
    if (!is.null(diagnostics[[param]]$converged)) {
      param_stats[[param]] <- diagnostics[[param]]$converged
    }
  }
}

n_params <- length(param_stats)
n_converged <- sum(unlist(param_stats), na.rm = TRUE)
convergence_rate <- if (n_params > 0) round(n_converged/n_params * 100, 1) else NA

cat("### Convergence Status\\n")
cat(sprintf("**Overall Convergence:** %s\\n", 
            if (!is.na(overall_converged)) {
              if (overall_converged) "✅ PASS" else "❌ FAIL"
            } else "⚠ INCONCLUSIVE"))

cat(sprintf("**Parameters Analyzed:** %d\\n", n_params))
cat(sprintf("**Parameters Converged:** %d (%.1f%%)", n_converged, convergence_rate))

if (convergence_rate >= 90) {
  cat("\\n\\n<div class=\"alert-success\">")
  cat("✅ **Excellent convergence.** All major parameters show R-hat < 1.1.")
  cat("</div>")
} else if (convergence_rate >= 80) {
  cat("\\n\\n<div class=\"alert-warning\">")
  cat("⚠ **Acceptable convergence.** Some parameters may need additional iterations.")
  cat("</div>")
} else {
  cat("\\n\\n<div class=\"alert-danger\">")
  cat("❌ **Poor convergence.** Consider increasing MCMC iterations or reparameterizing.")
  cat("</div>")
}
2. Detailed Parameter Diagnostics

2.1 Gelman-Rubin R-hat Statistics

The Gelman-Rubin diagnostic (R-hat) measures the ratio of between-chain variance to within-chain variance. Values close to 1 indicate good mixing and convergence.

{r
# 提取R-hat值
rhat_data <- data.frame()
for (param in names(diagnostics)) {
  if (param != "overall_convergence" && !is.null(diagnostics[[param]]$gelman_rubin)) {
    gelman_result <- diagnostics[[param]]$gelman_rubin
    if (!is.null(gelman_result$psrf)) {
      rhat_point <- gelman_result$psrf[1, 1]
      rhat_upper <- gelman_result$psrf[1, 2]
      
      rhat_data <- rbind(rhat_data, data.frame(
        Parameter = param,
        R_hat = round(rhat_point, 3),
        Upper_CI = round(rhat_upper, 3),
        Converged = rhat_point < 1.1,
        Status = ifelse(rhat_point < 1.1, "Good", "Poor")
      ))
    }
  }
}

# 按R-hat排序
if (nrow(rhat_data) > 0) {
  rhat_data <- rhat_data[order(rhat_data$R_hat, decreasing = TRUE), ]
  
  # 创建交互式表格
  DT::datatable(
    rhat_data,
    options = list(
      pageLength = 10,
      dom = "Bfrtip",
      buttons = c("copy", "csv", "excel"),
      columnDefs = list(
        list(className = "dt-center", targets = "_all"),
        list(
          targets = 3,  # Converged列
          render = DT::JS(
            "function(data, type, row, meta) {
              return data ? 
                '<span style=\"color: green;\">✓</span>' : 
                '<span style=\"color: red;\">✗</span>';
            }"
  )
),
list(
  targets = 4,  # Status列
  render = DT::JS(
    "function(data, type, row, meta) {
              if (data === \'Good\') {
                return \'<span class=\"badge badge-success\">Good</span>\';
              } else {
                return \'<span class=\"badge badge-danger\">Poor</span>\';
              }
            }"
  )
)
)
),
caption = "Table 1: Gelman-Rubin R-hat Statistics",
rownames = FALSE,
class = "display compact"
) %>% DT::formatStyle(
  "R_hat",
  background = DT::styleInterval(
    cuts = c(1.0, 1.05, 1.1, 1.2),
    values = c("#d4edda", "#c3e6cb", "#fff3cd", "#f8d7da", "#f5c6cb")
  )
)
}
#2.2 Effective Sample Size (ESS)

#Effective Sample Size measures the number of independent samples in the MCMC chain. Higher values indicate better mixing.

#{r
  # 提取ESS值
  ess_data <- data.frame()
  for (param in names(diagnostics)) {
    if (param != "overall_convergence" && !is.null(diagnostics[[param]]$effective_sample_size)) {
      ess_vals <- diagnostics[[param]]$effective_sample_size
      
      ess_data <- rbind(ess_data, data.frame(
        Parameter = param,
        Mean_ESS = round(mean(ess_vals), 0),
        Min_ESS = round(min(ess_vals), 0),
        Max_ESS = round(max(ess_vals), 0),
        Sufficient = mean(ess_vals) > 1000  # 通常阈值
      ))
    }
  }
  
  # 可视化ESS
  if (nrow(ess_data) > 0) {
    # 创建ESS条形图
    ess_plot_data <- reshape2::melt(ess_data[, c("Parameter", "Mean_ESS", "Min_ESS", "Max_ESS")], 
                                    id.vars = "Parameter")
    
    p_ess <- ggplot(ess_plot_data, aes(x = Parameter, y = value, fill = variable)) +
      geom_bar(stat = "identity", position = position_dodge(width = 0.7), alpha = 0.8) +
      geom_hline(yintercept = 1000, linetype = "dashed", color = "red", size = 1) +
      scale_fill_brewer(palette = "Set2", 
                        name = "ESS Type",
                        labels = c("Mean ESS", "Min ESS", "Max ESS")) +
      labs(title = "Effective Sample Size by Parameter",
           subtitle = "Red line indicates recommended minimum (ESS > 1000)",
           x = "Parameter",
           y = "Effective Sample Size") +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(hjust = 0.5, size = 14),
        plot.subtitle = element_text(hjust = 0.5, size = 10),
        legend.position = "bottom"
      ) +
      coord_flip()
    
    print(p_ess)
    
    # ESS表格
    cat("\\n\\n")
    knitr::kable(
      ess_data,
      caption = "Table 2: Effective Sample Size Statistics",
      col.names = c("Parameter", "Mean ESS", "Min ESS", "Max ESS", "Sufficient")
    )

    # 分析自相关
    autocorr_summary <- data.frame()
    autocorr_plots <- list()
    
    for (param in names(diagnostics)) {
      if (param != "overall_convergence" && !is.null(diagnostics[[param]]$autocorrelation)) {
        acf_data <- diagnostics[[param]]$autocorrelation
        
        if (!is.null(acf_data)) {
          # 提取不同滞后的自相关
          acf_lag1 <- if (!is.null(acf_data[[1]])) mean(abs(acf_data[[1]]), na.rm = TRUE) else NA
          acf_lag5 <- if (!is.null(acf_data[[2]])) mean(abs(acf_data[[2]]), na.rm = TRUE) else NA
          acf_lag10 <- if (!is.null(acf_data[[3]])) mean(abs(acf_data[[3]]), na.rm = TRUE) else NA
          
          autocorr_summary <- rbind(autocorr_summary, data.frame(
            Parameter = param,
            Lag1 = round(acf_lag1, 3),
            Lag5 = round(acf_lag5, 3),
            Lag10 = round(acf_lag10, 3),
            High_ACF = acf_lag1 > 0.5  # 高自相关标志
          ))
        }
      }
    }
    
    if (nrow(autocorr_summary) > 0) {
      # 创建热图显示自相关
      acf_melt <- reshape2::melt(autocorr_summary[, 1:4], id.vars = "Parameter")
      
      p_acf <- ggplot(acf_melt, aes(x = variable, y = Parameter, fill = value)) +
        geom_tile(color = "white", size = 1) +
        geom_text(aes(label = sprintf("%.3f", value)), color = "black", size = 3.5) +
        scale_fill_gradient2(
          low = "#2166ac",
          mid = "#f7f7f7",
          high = "#b2182b",
          midpoint = 0.3,
          limits = c(0, 1),
          name = "Autocorrelation"
        ) +
        labs(
          title = "Autocorrelation by Parameter and Lag",
          x = "Lag",
          y = "Parameter"
        ) +
        theme_minimal() +
        theme(
          axis.text.x = element_text(angle = 0, hjust = 0.5),
          plot.title = element_text(hjust = 0.5, size = 14),
          panel.grid = element_blank()
        )
      
      print(p_acf)
      
      # 高自相关警告
      high_acf_params <- autocorr_summary$Parameter[autocorr_summary$High_ACF]
      if (length(high_acf_params) > 0) {
        cat("\\n\\n<div class=\"alert-warning\">")
        cat("**Warning:** High autocorrelation detected for parameters: ")
        cat(paste(high_acf_params, collapse = ", "))
        cat(". Consider increasing thinning interval.")
        cat("</div>")
      }
      
      # 这里需要实际的MCMC样本数据
      # 由于在报告中无法访问原始样本，我们提供占位符说明
      
      cat("\\n### Trace and Density Plots\\n")
      cat("Trace plots show the evolution of parameter values across iterations. ")
      cat("Good mixing shows random oscillation around a stable mean.\\n")
      cat("\\n")
      cat("Density plots show the posterior distribution of parameters. ")
      cat("Well-behaved posteriors should be unimodal and smooth.\\n")
      cat("\\n")
      cat("**Note:** To generate trace and density plots, run the diagnostic functions ")
      cat("in the main R environment:\\n")
      cat("\\n```r")
      cat("# Example code for generating diagnostic plots")
      cat("plot_mcmc_convergence(model_result, type = \"trace\")")
      cat("plot_mcmc_convergence(model_result, type = \"density\")")
      cat("```")
      
      convergence_issues <- c()
      recommendations <- list()
      
      # 检查R-hat问题
      if (exists("rhat_data")) {
        poor_rhat <- rhat_data$Parameter[rhat_data$R_hat >= 1.1]
        if (length(poor_rhat) > 0) {
          convergence_issues <- c(convergence_issues, 
                                  sprintf("High R-hat for: %s", paste(poor_rhat, collapse = ", ")))
          recommendations$rhat <- c(
            "1. Increase number of MCMC iterations",
            "2. Increase burn-in period",
            "3. Run more chains (minimum 4 recommended)",
            "4. Check for parameter identifiability issues"
          )
        }
      }
      
      # 检查ESS问题
      if (exists("ess_data")) {
        low_ess <- ess_data$Parameter[ess_data$Mean_ESS < 1000]
        if (length(low_ess) > 0) {
          convergence_issues <- c(convergence_issues,
                                  sprintf("Low ESS for: %s", paste(low_ess, collapse = ", ")))
          recommendations$ess <- c(
            "1. Increase thinning interval",
            "2. Use stronger priors to improve mixing",
            "3. Consider reparameterization",
            "4. Check for high autocorrelation"
          )
        }
      }
      
      # 检查自相关问题
      if (exists("autocorr_summary")) {
        high_acf <- autocorr_summary$Parameter[autocorr_summary$High_ACF]
        if (length(high_acf) > 0) {
          convergence_issues <- c(convergence_issues,
                                  sprintf("High autocorrelation for: %s", paste(high_acf, collapse = ", ")))
          recommendations$acf <- c(
            "1. Increase thinning rate",
            "2. Use parameter expansion techniques",
            "3. Consider alternative sampling algorithms (NUTS, HMC)",
            "4. Check for model misspecification"
          )
        }
      }
      
      cat("### Identified Issues\\n")
      if (length(convergence_issues) > 0) {
        cat("<div class=\"alert-warning\">")
        for (issue in convergence_issues) {
          cat(sprintf("• %s\\n", issue))
        }
        cat("</div>")
      } else {
        cat("<div class=\"alert-success\">")
        cat("✅ No major convergence issues detected.")
        cat("</div>")
      }
      
      cat("\\n### Recommended Actions\\n")
      if (length(recommendations) > 0) {
        cat("<div class=\"parameter-card\">")
        for (type in names(recommendations)) {
          cat(sprintf("**%s:**\\n", toupper(type)))
          for (rec in recommendations[[type]]) {
            cat(sprintf("  • %s\\n", rec))
          }
          cat("\\n")
        }
        cat("</div>")
      } else {
        cat("<div class=\"alert-success\">")
        cat("**No actions required.** MCMC appears to have converged satisfactorily.")
        cat("</div>")
      }
      
      # 总体建议
      cat("\\n### General Best Practices\\n")
      cat("<div class=\"parameter-card\">")
      cat("1. **Always run multiple chains** (minimum 3, ideally 4-8)")
      cat("\\n2. **Monitor R-hat statistics** (target: < 1.1 for all parameters)")
      cat("\\n3. **Check effective sample size** (target: ESS > 1000 per chain)")
      cat("\\n4. **Examine trace plots visually** for good mixing")
      cat("\\n5. **Perform posterior predictive checks** to validate model fit")
      cat("\\n6. **Use prior predictive checks** to ensure priors are reasonable")
      cat("</div>")
    }
  }
')
  
  # 写入临时文件
  writeLines(rmd_content, temp_rmd)
  
  # 渲染报告
  tryCatch({
    rmarkdown::render(temp_rmd, 
                     output_file = basename(output_file),
                     output_dir = dirname(output_file),
                     quiet = TRUE,
                     envir = new.env(parent = globalenv()))
    
    cat(sprintf("✅ 诊断报告已成功生成: %s\n", normalizePath(output_file)))
    
  }, error = function(e) {
    cat(sprintf("❌ 报告生成失败: %s\n", e$message))
    cat("生成简化HTML报告...\n")
    generate_simple_diagnostic_report(diagnostics, output_file, title)
  })
  
  # 清理临时文件
  unlink(temp_rmd)
  
  return(output_file)
}

# 简化版诊断报告
generate_simple_diagnostic_report <- function(diagnostics, output_file, title) {
  html_content <- sprintf('
<!DOCTYPE html>
<html>
<head>
  <title>%s</title>
  <meta charset="UTF-8">
  <style>
    body { font-family: Arial, sans-serif; margin: 40px; }
    h1 { color: #333; border-bottom: 2px solid #4CAF50; }
    .good { color: green; font-weight: bold; }
    .warning { color: orange; font-weight: bold; }
    .bad { color: red; font-weight: bold; }
    table { border-collapse: collapse; width: 100%%; margin: 20px 0; }
    th, td { border: 1px solid #ddd; padding: 8px; text-align: left; }
    th { background-color: #4CAF50; color: white; }
    tr:nth-child(even) { background-color: #f2f2f2; }
  </style>
</head>
<body>
  <h1>%s</h1>
  <p><strong>Generated:</strong> %s</p>
  <h2>Convergence Summary</h2>
  <table>
    <tr>
      <th>Parameter</th>
      <th>R-hat</th>
      <th>Status</th>
    </tr>', title, title, Sys.time())
  
  for (param in names(diagnostics)) {
    if (param != "overall_convergence" && !is.null(diagnostics[[param]]$rhat)) {
      rhat_val <- diagnostics[[param]]$rhat
      status <- if (rhat_val < 1.1) "good" else if (rhat_val < 1.2) "warning" else "bad"
      status_text <- if (rhat_val < 1.1) "✓ Good" else if (rhat_val < 1.2) "⚠ Warning" else "✗ Poor"
      
      html_content <- paste0(html_content, sprintf('
    <tr>
      <td>%s</td>
      <td>%.3f</td>
      <td class="%s">%s</td>
    </tr>', param, rhat_val, status, status_text))
    }
  }
  
  html_content <- paste0(html_content, '
  </table>
  <hr>
  <p><em>Generated by Ando2024 Replication Package</em></p>
</body>
</html>')
  
  writeLines(html_content, output_file)
  cat(sprintf("简化报告已生成: %s\n", output_file))
  return(output_file)
}

# 自相关诊断图
plot_autocorrelation_diagnostics <- function(model_result) {
  if (is.null(model_result$convergence_diagnostics)) {
    warning("没有收敛诊断信息")
    return(NULL)
  }
  
  diag_info <- model_result$convergence_diagnostics
  samples <- model_result$posterior_samples
  
  autocorr_plots <- list()
  
  # sigma2自相关
  if (!is.null(samples$sigma2_samples)) {
    acf_result <- acf(samples$sigma2_samples, plot = FALSE, lag.max = 50)
    df_acf <- data.frame(
      lag = acf_result$lag,
      acf = acf_result$acf
    )
    
    autocorr_plots$sigma2 <- ggplot(df_acf, aes(x = lag, y = acf)) +
      geom_bar(stat = "identity", fill = "steelblue", alpha = 0.7) +
      geom_hline(yintercept = 0.1, color = "red", linetype = "dashed") +
      geom_hline(yintercept = -0.1, color = "red", linetype = "dashed") +
      labs(title = "Autocorrelation: sigma2",
           x = "Lag",
           y = "ACF") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
  }
  
  # kappa自相关
  if (!is.null(samples$kappa_samples)) {
    acf_result <- acf(samples$kappa_samples, plot = FALSE, lag.max = 50)
    df_acf <- data.frame(
      lag = acf_result$lag,
      acf = acf_result$acf
    )
    
    autocorr_plots$kappa <- ggplot(df_acf, aes(x = lag, y = acf)) +
      geom_bar(stat = "identity", fill = "darkgreen", alpha = 0.7) +
      geom_hline(yintercept = 0.1, color = "red", linetype = "dashed") +
      geom_hline(yintercept = -0.1, color = "red", linetype = "dashed") +
      labs(title = "Autocorrelation: kappa",
           x = "Lag",
           y = "ACF") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
  }
  
  if (length(autocorr_plots) > 0) {
    p <- do.call(grid.arrange, c(autocorr_plots, ncol = 2))
    return(p)
  }
  
  return(NULL)
}

# 诊断MCMC收敛（包装函数）
diagnose_mcmc_convergence <- function(model_result) {
  if (!inherits(model_result, "bqvar_result")) {
    stop("输入必须是bqvar_result对象")
  }
  
  # 直接返回模型结果中的诊断信息
  if (!is.null(model_result$convergence_diagnostics)) {
    return(model_result$convergence_diagnostics)
  }
  
  # 如果没有诊断信息，尝试计算
  if (!is.null(model_result$posterior_samples)) {
    # 简化的单链诊断
    diagnostics <- compute_single_chain_diagnostics(model_result$posterior_samples)
    return(diagnostics)
  }
  
  warning("无法计算收敛诊断：缺少必要的样本数据")
  return(NULL)
}