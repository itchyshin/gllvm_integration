# plotly plots of ordinationa

########

library(MASS)
library(Matrix)
library(dplyr)
library(tidyr)
library(tibble)
library(glmmTMB)
library(ggplot2)
library(ggrepel)
library(patchwork)
library(plotly)

set.seed(100)

# ============================================================
# 1) Setup & Simulation (K=3)
# ============================================================
n_ind    <- 200
n_obs    <- 15
n_traits <- 10
K        <- 3  # Updated to simulate 3 dimensions

v_ind <- 0.7
v_e   <- 0.35
me_sd <- seq(0.08, 0.45, length.out = n_traits)
names(me_sd) <- paste0("B", 1:n_traits)

make_factor_cov <- function(Lambda, psi, u, target_var, jitter = 1e-6) {
  Psi <- diag(psi, ncol(Lambda), ncol(Lambda))
  Sigma_raw <- Lambda %*% Psi %*% t(Lambda) + diag(u)
  sc <- target_var / mean(diag(Sigma_raw))
  Sigma_raw <- Sigma_raw * sc
  as.matrix(nearPD(Sigma_raw + diag(jitter, nrow(Sigma_raw)))$mat)
}

# ----------------------------
# Between-individual covariance (3D)
# ----------------------------
Lambda_B <- matrix(0, n_traits, K)
Lambda_B[c(1,2), 1] <- c(-1.00, -0.70)
Lambda_B[c(7,8), 1] <- c( 0.90,  0.60)
Lambda_B[c(9,10),1] <- c( 0.35,  0.25)
Lambda_B[c(3,4,5),2] <- c(0.85, 0.55, 0.25)
Lambda_B[6,2]        <- -0.15
Lambda_B[8,2]        <-  0.08
Lambda_B[10,2]       <- -0.05
Lambda_B[c(1,4,9),3] <- c(0.60, -0.50, 0.40) # Add a 3rd dimension

psi_B <- c(0.9, 0.5, 0.4)
u_B <- c(0.25, 0.30, 0.25, 0.22, 0.35, 0.70, 0.22, 0.30, 0.40, 0.65)
cov_ind <- make_factor_cov(Lambda_B, psi_B, u_B, target_var = v_ind)

# ----------------------------
# Within-individual covariance (3D)
# ----------------------------
Lambda_W <- matrix(0, n_traits, K)
Lambda_W[c(1,2), 1] <- c(-0.85, -0.65)
Lambda_W[c(7,8), 1] <- c( 0.75,  0.55)
Lambda_W[c(9,10),1] <- c( 0.45,  0.35)
Lambda_W[c(3,4,5), 2] <- c(0.75, 0.55, 0.35)
Lambda_W[6, 2]        <- -0.40
Lambda_W[10,2]        <-  0.30
Lambda_W[c(2,5,7),3]  <- c(0.40, 0.60, -0.30) # Add a 3rd dimension

psi_W <- c(1.0, 0.8, 0.5)
u_W <- c(0.18, 0.18, 0.22, 0.22, 0.25, 0.28, 0.18, 0.20, 0.20, 0.22)
cov_e <- make_factor_cov(Lambda_W, psi_W, u_W, target_var = v_e)

# Assemble data
ind_intercepts <- mvrnorm(n_ind, mu = rep(0, n_traits), Sigma = cov_ind)
df_list <- lapply(1:n_ind, function(i) {
  occ_resid <- mvrnorm(n_obs, mu = rep(0, n_traits), Sigma = cov_e)
  ind_data  <- sweep(occ_resid, 2, ind_intercepts[i, ], "+")
  meas_err  <- matrix(
    rnorm(n_obs * n_traits, mean = 0, sd = rep(me_sd, each = n_obs)),
    nrow = n_obs, ncol = n_traits
  )
  data.frame(ID = i, obs = 1:n_obs, ind_data + meas_err)
})

df <- bind_rows(df_list)
colnames(df)[3:(n_traits + 2)] <- paste0("B", 1:n_traits)

df_long <- df %>%
  pivot_longer(cols = starts_with("B"), names_to = "trait", values_to = "value") %>%
  mutate(
    trait  = factor(trait, levels = paste0("B", 1:n_traits)),
    ID     = factor(ID),
    obs_ID = factor(paste(ID, obs, sep = "_")),
    value  = as.numeric(scale(value))
  )

# ============================================================
# 2) Fit two-level GLLVM (d_B = 3, d_W = 3)
# ============================================================
fit3 <- glmmTMB(
  value ~ 0 + trait +
    rr(0 + trait | ID,     d = 3) + diag(0 + trait | ID) +
    rr(0 + trait | obs_ID, d = 3) + diag(0 + trait | obs_ID),
  dispformula = ~ 0,
  data = df_long,
  control = glmmTMBControl(optCtrl = list(iter.max = 1e5, eval.max = 1e5))
)



# ============================================================
# 3) The Universal Plotly Ordination Function (Fully Unified)
# ============================================================

plot_gllm_ordination <- function(model, df_raw, level = c("between", "within"), 
                                 title_str = "Interactive Ordination", plot_d = NULL) {
  
  level <- match.arg(level)
  vc <- VarCorr(model)$cond
  
  if(level == "between") {
    cor_mat <- attr(vc$ID, "correlation")
    color_scale <- "Viridis"
    emp_data <- df_raw %>% group_by(ID, trait) %>% summarise(val = mean(value), .groups = "drop") %>%
      pivot_wider(names_from = trait, values_from = val) %>% column_to_rownames("ID")
  } else {
    cor_mat <- attr(vc$obs_ID, "correlation")
    color_scale <- "Plasma"
    emp_data <- df_raw %>% group_by(ID, trait) %>% mutate(val = value - mean(value)) %>%
      ungroup() %>% pivot_wider(id_cols = obs_ID, names_from = trait, values_from = val) %>%
      column_to_rownames("obs_ID")
  }
  
  traits_clean <- gsub("^trait", "", rownames(cor_mat))
  dimnames(cor_mat) <- list(traits_clean, traits_clean)
  emp_mat <- scale(as.matrix(emp_data[, rownames(cor_mat)]), center = TRUE, scale = FALSE)
  pca <- prcomp(cor_mat, center = TRUE, scale = FALSE)
  
  model_d <- if(level == "between") ncol(as.matrix(vc[grep("^ID", names(vc))][[1]])) else ncol(as.matrix(vc[grep("^obs_ID", names(vc))][[1]]))
  if (is.null(plot_d)) plot_d <- model_d else if (plot_d > model_d) plot_d <- model_d
  
  rot <- pca$rotation[, 1:plot_d, drop = FALSE]  
  load_df <- as.data.frame(rot)
  load_df$Trait <- rownames(load_df)
  names(load_df)[1:plot_d] <- paste0("L", 1:plot_d)
  
  scores <- emp_mat %*% rot
  scores_df <- as.data.frame(scores)
  names(scores_df) <- paste0("S", 1:plot_d)
  scores_df$ID <- rownames(scores_df)
  
  # -------------------------------------------------------------------
  # 1D Plot (Smart Staggered Labels)
  # -------------------------------------------------------------------
  if(plot_d == 1) {
    scores_df$y_jitter <- runif(nrow(scores_df), -0.15, 0.15)
    max_score <- max(abs(scores_df$S1), na.rm = TRUE)
    max_load  <- max(abs(load_df$L1), na.rm = TRUE)
    arrow_mult <- 0.9 * max_score / max_load
    
    order_idx <- order(load_df$L1)
    stagger_seq <- rep_len(c(0.08, -0.08, 0.16, -0.16, 0.24, -0.24), nrow(load_df))
    y_pos <- numeric(nrow(load_df))
    y_pos[order_idx] <- stagger_seq
    
    fig <- plot_ly() %>% add_markers(data = scores_df, x = ~S1, y = ~y_jitter,
                                     marker = list(size = 7, color = ~S1, colorscale = color_scale, opacity = 0.6, line = list(color = "white", width = 0.5)),
                                     text = ~paste("ID:", ID, "<br>Score 1:", round(S1, 3)), hoverinfo = "text", name = "Individuals")
    
    arrows_1d <- lapply(1:nrow(load_df), function(i) {
      list(x = load_df$L1[i] * arrow_mult, y = 0, xref = "x", yref = "y", axref = "x", ayref = "y", ax = 0, ay = 0, 
           text = "", showarrow = TRUE, arrowhead = 2, arrowsize = 1.2, arrowwidth = 2.5, arrowcolor = "black")
    })
    
    labels_1d <- lapply(1:nrow(load_df), function(i) {
      list(x = load_df$L1[i] * arrow_mult, y = y_pos[i], text = load_df$Trait[i], showarrow = FALSE, font = list(color = "#D32F2F", size = 15, family = "Arial Black"))
    })
    
    lines_1d <- lapply(1:nrow(load_df), function(i) {
      list(type = "line", x0 = load_df$L1[i] * arrow_mult, y0 = 0, x1 = load_df$L1[i] * arrow_mult, y1 = y_pos[i] * 0.8, line = list(color = "grey", width = 1, dash = "dot"))
    })
    
    fig <- fig %>% layout(title = title_str, xaxis = list(title = "Factor 1 Score", zeroline = TRUE, zerolinewidth = 2, zerolinecolor = "black"),
                          yaxis = list(title = "", showticklabels = FALSE, zeroline = TRUE, zerolinewidth = 1, zerolinecolor = "grey", range = c(-0.35, 0.35)),
                          annotations = c(arrows_1d, labels_1d), shapes = lines_1d, showlegend = FALSE, hovermode = "closest")
    return(fig)
  }
  
  # -------------------------------------------------------------------
  # 2D Plot (Custom Physics Repulsion Engine + SOLID AXES)
  # -------------------------------------------------------------------
  if(plot_d == 2) {
    max_score_r <- max(sqrt(scores_df$S1^2 + scores_df$S2^2), na.rm = TRUE)
    max_load_r  <- max(sqrt(load_df$L1^2 + load_df$L2^2), na.rm = TRUE)
    arrow_mult  <- 0.90 * max_score_r / max_load_r
    
    lx <- load_df$L1 * arrow_mult
    ly <- load_df$L2 * arrow_mult
    
    angles <- atan2(ly, lx)
    push_dist <- max_score_r * 0.12 
    lx_text <- lx + cos(angles) * push_dist
    ly_text <- ly + sin(angles) * push_dist
    
    min_dist <- max_score_r * 0.20 
    for(iter in 1:150) {
      for(i in 1:(nrow(load_df)-1)) {
        for(j in (i+1):nrow(load_df)) {
          dx <- lx_text[i] - lx_text[j]
          dy <- ly_text[i] - ly_text[j]
          dist <- sqrt(dx^2 + dy^2)
          if(dist < min_dist && dist > 0.001) {
            push <- (min_dist - dist) / 2
            lx_text[i] <- lx_text[i] + (dx/dist) * push
            ly_text[i] <- ly_text[i] + (dy/dist) * push
            lx_text[j] <- lx_text[j] - (dx/dist) * push
            ly_text[j] <- ly_text[j] - (dy/dist) * push
          }
        }
      }
    }
    
    fig <- plot_ly() %>% add_markers(data = scores_df, x = ~S1, y = ~S2,
                                     marker = list(size = 6, color = ~S1, colorscale = color_scale, opacity = 0.6, line = list(color = "white", width = 0.5)),
                                     text = ~paste("ID:", ID, "<br>F1:", round(S1, 3), "<br>F2:", round(S2, 3)), hoverinfo = "text", name = "Individuals")
    
    arrows_2d <- lapply(1:nrow(load_df), function(i) {
      list(x = lx[i], y = ly[i], xref = "x", yref = "y", ax = 0, ay = 0, axref = "x", ayref = "y", text = "", showarrow = TRUE, arrowhead = 2, arrowsize = 1.2, arrowwidth = 2.5, arrowcolor = "black")
    })
    
    labels_2d <- lapply(1:nrow(load_df), function(i) {
      list(x = lx_text[i], y = ly_text[i], text = load_df$Trait[i], showarrow = FALSE, font = list(color = "#D32F2F", size = 15, family = "Arial Black"))
    })
    
    lines_2d <- lapply(1:nrow(load_df), function(i) {
      list(type = "line", x0 = lx[i], y0 = ly[i], x1 = lx_text[i], y1 = ly_text[i], line = list(color = "grey", width = 1, dash = "dot"))
    })
    
    fig <- fig %>% layout(title = title_str, xaxis = list(title = "Factor 1", zeroline = TRUE, zerolinewidth = 1.5),
                          yaxis = list(title = "Factor 2", zeroline = TRUE, zerolinewidth = 1.5, scaleanchor = "x", scaleratio = 1),
                          annotations = c(arrows_2d, labels_2d), shapes = lines_2d, showlegend = FALSE, hovermode = "closest")
    return(fig)
  }
  
  # -------------------------------------------------------------------
  # 3D Plot (Interactive Scatter with Cones & Dotted Connections)
  # -------------------------------------------------------------------
  if(plot_d == 3) {
    mult <- (max(abs(as.matrix(scores_df[,1:3]))) / max(abs(as.matrix(load_df[,1:3])))) * 0.8
    
    fig <- plot_ly() %>% add_markers(data = scores_df, x = ~S1, y = ~S2, z = ~S3,
                                     marker = list(size = 4, color = ~S1, colorscale = color_scale, opacity = 0.7, line = list(color = "white", width = 0.5)),
                                     text = ~paste("ID:", ID, "<br>F1:", round(S1,3), "<br>F2:", round(S2,3), "<br>F3:", round(S3,3)), hoverinfo = "text", name = "Data Points")
    
    for(i in 1:nrow(load_df)) {
      # 1. The solid black shaft of the arrow
      fig <- fig %>% add_trace(x = c(0, load_df$L1[i] * mult), y = c(0, load_df$L2[i] * mult), z = c(0, load_df$L3[i] * mult),
                               type = "scatter3d", mode = "lines", line = list(color = "black", width = 6), hoverinfo = "none", showlegend = FALSE) 
      
      # 2. NEW: The faint dotted line connecting the tip of the arrow to the floating text label
      fig <- fig %>% add_trace(x = c(load_df$L1[i] * mult, load_df$L1[i] * mult * 1.15), 
                               y = c(load_df$L2[i] * mult, load_df$L2[i] * mult * 1.15), 
                               z = c(load_df$L3[i] * mult, load_df$L3[i] * mult * 1.15),
                               type = "scatter3d", mode = "lines", line = list(color = "grey", width = 2, dash = "dot"), hoverinfo = "none", showlegend = FALSE) 
    }
    
    # 3. Draw the physical 3D Cones (arrowheads) at the tips!
    cone_size <- max(abs(as.matrix(scores_df[,1:3]))) * 0.15
    fig <- fig %>% add_trace(
      type = "cone",
      x = load_df$L1 * mult, y = load_df$L2 * mult, z = load_df$L3 * mult,
      u = load_df$L1 * mult, v = load_df$L2 * mult, w = load_df$L3 * mult,
      anchor = "tip", sizemode = "absolute", sizeref = cone_size,
      colorscale = list(c(0, "#000000"), c(1, "#000000")), showscale = FALSE, hoverinfo = "none", name = "Arrowheads"
    )
    
    # 4. Add the text slightly further out (1.15) to sit at the end of the dotted lines
    fig <- fig %>% add_text(x = load_df$L1 * mult * 1.15, y = load_df$L2 * mult * 1.15, z = load_df$L3 * mult * 1.15,
                            text = load_df$Trait, name = "Traits", hoverinfo = "none", textfont = list(color = "#D32F2F", size = 14, family = "Arial Black")) %>%
      layout(title = title_str, scene = list(xaxis = list(title="Factor 1"), yaxis = list(title="Factor 2"), zaxis = list(title="Factor 3")), showlegend = FALSE)
    
    return(fig)
  }
}

# -------------------------------------------------------------------
# Visualization
# -------------------------------------------------------------------

# View the dynamic, jittered 1D strip chart
plot_gllm_ordination(fit3, df_long, level = "between", title_str = "Interactive 1D Dominant Axis", plot_d = 1)

# View the mathematically constrained 2D interactive biplot
plot_gllm_ordination(fit3, df_long, level = "between", title_str = "Interactive 2D Syndrome", plot_d = 2)

# View the full 3D interactive plot
plot_gllm_ordination(fit3, df_long, level = "between", title_str = "Interactive Full 3D Syndrome", plot_d = 3)