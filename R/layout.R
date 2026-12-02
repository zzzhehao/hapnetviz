# ==============================================================================
# FAST VECTORIZED GEOMETRY HELPER FUNCTIONS
# ==============================================================================

.vec_ccw <- function(ax, ay, bx, by, cx, cy) {
    (cy - ay) * (bx - ax) > (by - ay) * (cx - ax)
}

.vec_edges_intersect <- function(ax, ay, bx, by, cx, cy, dx, dy) {
    (.vec_ccw(ax, ay, cx, cy, dx, dy) != .vec_ccw(bx, by, cx, cy, dx, dy)) & 
    (.vec_ccw(ax, ay, bx, by, cx, cy) != .vec_ccw(ax, ay, bx, by, dx, dy))
}

.vec_dist_pt_seg <- function(px, py, x1, y1, x2, y2) {
    dx <- x2 - x1
    dy <- y2 - y1
    l2 <- dx^2 + dy^2
    l2[l2 == 0] <- 1e-6 
    
    t <- pmax(0, pmin(1, ((px - x1) * dx + (py - y1) * dy) / l2))
    proj_x <- x1 + t * dx
    proj_y <- y1 + t * dy
    
    sqrt((px - proj_x)^2 + (py - proj_y)^2)
}

.profile_graph <- function(graph, t1_score = 3) {
    if (!tidygraph::is.tbl_graph(graph)) graph <- tidygraph::as_tbl_graph(graph)
  
    graph <- graph |>
        tidygraph::activate(nodes) |>
            dplyr::mutate(
                degree = tidygraph::centrality_degree(),
                is_orphan = degree == 0,
                is_peripheral = degree == 1,
                is_skeleton = degree > 1,
                node_id = dplyr::row_number()
            )
  
    if (any(igraph::V(graph)$is_orphan)) stop("Orphan nodes detected.")
  
    graph <- graph |>
        tidygraph::activate(edges) |>
            dplyr::mutate(
                from_is_skel = tidygraph::.N()$is_skeleton[from],
                to_is_skel = tidygraph::.N()$is_skeleton[to],
                edge_type = dplyr::case_when(from_is_skel & to_is_skel ~ 1, TRUE ~ 2),
                edge_score = ifelse(edge_type == 1, t1_score, 1)
            )
  
    graph <- graph |>
        tidygraph::activate(nodes) |>
        dplyr::mutate(
        node_score = sapply(node_id, function(id) {
            incident_edges <- igraph::incident(graph, id, mode = "all")
            sum(incident_edges$edge_score)
        })
        )
    
    return(graph)
}

# ==============================================================================
# DEVELOPER DIALS: CENTRALIZED PENALTY WEIGHTS
# ==============================================================================

.get_layout_weights <- function() {
    list(
        cross = 100,           # Edge crossings (Most strictly forbidden)
        col_hard = 50,         # Hard collisions (Overlapping elements)
        prox_soft = 0.1,       # Soft proximity repulsions (Multiplier for exp curve)
        area_base = 0.005,     # Base area penalty (Prevents aimless wandering)
        area_exp = 1,          # Expansion step sum penalty
        density_sprawl = 0.5,  # Rubber-band density snap (Fights loose empty space)
        aspect_ratio = 35,     # Aspect ratio deviation (Heavily dialed UP to enforce shape)
        edge_ci = 2,           # Outlier edge lengths
        edge_large = 7,
        edge_wig = 0.2,
        star_sd = 5            # Starburst Beauty (Penalizes chaotic hub branch lengths)
    )
}


# ==============================================================================
# SEPARATED COST SCORING ENGINE (Optimized for Base R Vectors)
# ==============================================================================

.calculate_graph_cost <- function(
    cx, cy, r, V, sb, b, prop_ex,
    ee_from_i, ee_to_i, ee_from_j, ee_to_j,
    nn_i, nn_j, nn_gdist,
    ne_n, ne_from, ne_to, ne_gdist,
    aspect_ratio = 1, all_e_from = NULL, all_e_to = NULL,
    is_skel = NULL, starbursts = NULL, weights = NULL,
    all_e_steps = NULL, step_threshold = 5, base_dist = 1
) {
    if (is.null(weights)) weights <- .get_layout_weights()
    cost <- 0
    new_guilt <- rep(1, V)
    e_exp_suggest <- rep(0, V) # Advice array for next mutation
    
    # 1. Edge Crossings
    if (length(ee_from_i) > 0) {
        ax <- cx[ee_from_i]; ay <- cy[ee_from_i]
        bx <- cx[ee_to_i];   by <- cy[ee_to_i]
        cx_ <- cx[ee_from_j]; cy_ <- cy[ee_from_j]
        dx <- cx[ee_to_j];   dy <- cy[ee_to_j]
        
        crosses <- .vec_edges_intersect(ax, ay, bx, by, cx_, cy_, dx, dy)
        if (any(crosses)) {
            cost <- cost + (sum(crosses) * weights$cross)
            bad_idx <- which(crosses)
            for (idx in bad_idx) {
                new_guilt[ee_from_i[idx]] <- new_guilt[ee_from_i[idx]] + 10
                new_guilt[ee_from_j[idx]] <- new_guilt[ee_from_j[idx]] + 10
            }
        }
    }
    
    # 2. Node-Node Collisions & Topology-Aware Repulsion
    if (length(nn_i) > 0) {
        d_sq <- (cx[nn_i] - cx[nn_j])^2 + (cy[nn_i] - cy[nn_j])^2
        req_d <- r[nn_i] + r[nn_j] + (sb * b)
        
        colls <- d_sq < (req_d^2)
        if (any(colls)) {
            cost <- cost + (sum(colls) * weights$col_hard)
            bad_idx <- which(colls)
            for (idx in bad_idx) {
                new_guilt[nn_i[idx]] <- new_guilt[nn_i[idx]] + 5
                new_guilt[nn_j[idx]] <- new_guilt[nn_j[idx]] + 5
            }
        }
        
        dist_nn <- sqrt(d_sq) + 1e-6 
        dz_mult_nn <- ifelse(nn_gdist == 1, 1.5, pmin(10, 1 + nn_gdist))
        danger_bound_nn <- req_d * dz_mult_nn
        danger_zone_nn <- dist_nn < danger_bound_nn & !colls
        
        if (any(danger_zone_nn)) {
            depth <- (danger_bound_nn[danger_zone_nn] - dist_nn[danger_zone_nn]) / 
                     (danger_bound_nn[danger_zone_nn] - req_d[danger_zone_nn])
                     
            prox_penalty_nn <- weights$prox_soft * (exp(4 * depth) - 1)
            cost <- cost + sum(prox_penalty_nn)
            
            bad_idx_soft <- which(danger_zone_nn)
            for (idx in bad_idx_soft) {
                new_guilt[nn_i[idx]] <- new_guilt[nn_i[idx]] + 1
                new_guilt[nn_j[idx]] <- new_guilt[nn_j[idx]] + 1
            }
        }
    }
    
    # 3. Node-Edge Overlaps & Topology-Aware Repulsion
    if (length(ne_n) > 0) {
        dist_ne <- .vec_dist_pt_seg(cx[ne_n], cy[ne_n], cx[ne_from], cy[ne_from], cx[ne_to], cy[ne_to])
        req_dist_ne <- r[ne_n] + (sb * b)
        
        colls_ne <- dist_ne < req_dist_ne
        if (any(colls_ne)) {
            cost <- cost + (sum(colls_ne) * weights$col_hard)
            bad_idx <- which(colls_ne)
            for (idx in bad_idx) {
                new_guilt[ne_n[idx]] <- new_guilt[ne_n[idx]] + 5
                new_guilt[ne_from[idx]] <- new_guilt[ne_from[idx]] + 5
            }
        }
        
        dist_ne_safe <- dist_ne + 1e-6
        dz_mult_ne <- ifelse(ne_gdist == 1, 1.5, pmin(10, 1 + ne_gdist))
        danger_bound_ne <- req_dist_ne * dz_mult_ne
        danger_zone_ne <- dist_ne_safe < danger_bound_ne & !colls_ne
        
        if (any(danger_zone_ne)) {
            depth <- (danger_bound_ne[danger_zone_ne] - dist_ne_safe[danger_zone_ne]) / 
                     (danger_bound_ne[danger_zone_ne] - req_dist_ne[danger_zone_ne])
                     
            prox_penalty_ne <- weights$prox_soft * (exp(4 * depth) - 1)
            cost <- cost + sum(prox_penalty_ne)
            
            bad_idx_soft <- which(danger_zone_ne)
            for (idx in bad_idx_soft) {
                new_guilt[ne_n[idx]] <- new_guilt[ne_n[idx]] + 1
                new_guilt[ne_from[idx]] <- new_guilt[ne_from[idx]] + 1
            }
        }
    }
    
    # 4. Canvas Area & Density 
    w <- max(cx) - min(cx)
    h <- max(cy) - min(cy)
    if (w < 1e-6) w <- 1e-6
    if (h < 1e-6) h <- 1e-6
    
    area <- w * h
    cost <- cost + (sum(prop_ex) * weights$area_exp)
    cost <- cost + (area * weights$area_base) 
    
    required_node_area <- sum(pi * (r + (sb * b))^2)
    sprawl_ratio <- area / required_node_area
    
    if (sprawl_ratio > 15) {
        density_penalty <- weights$density_sprawl * (exp((sprawl_ratio - 15) * 0.2) - 1)
        cost <- cost + density_penalty
        new_guilt[is_skel] <- new_guilt[is_skel] + 1
    }
    
    # 5. Exponential Aspect Ratio Penalty
    current_ar <- h / w
    ar_diff <- abs(current_ar - aspect_ratio)
    cost <- cost + (weights$aspect_ratio * (exp(ar_diff) - 1))
    
    # 6. Smart Edge Length Optimizations (Based on Mutation Counts)
    if (!is.null(all_e_from) && length(all_e_from) > 0) {
        edge_lens <- sqrt((cx[all_e_from] - cx[all_e_to])^2 + (cy[all_e_from] - cy[all_e_to])^2)
        
        idx_small <- which(all_e_steps <= step_threshold)
        idx_large <- which(all_e_steps > 50)
        idx_mid <- which(all_e_steps > step_threshold & all_e_steps <= 50)
        
        # 6A. Small Edges (Keep them compact!)
        if (length(idx_small) > 0) {
            # Expected length is just the base grid distance + node radii
            expected_L <- base_dist + r[all_e_from[idx_small]] + r[all_e_to[idx_small]]
            ratio <- edge_lens[idx_small] / expected_L
            
            outliers <- ratio > 1.3 # Allow a 30% wiggle room before penalizing
            if (any(outliers)) {
                bad_ratio <- ratio[outliers]
                penalties <- weights$edge_ci * 5 * (exp(bad_ratio - 1.3) - 1)
                cost <- cost + sum(penalties)
                
                bad_from <- all_e_from[idx_small][outliers]
                bad_to <- all_e_to[idx_small][outliers]
                severity <- 0.05 * (exp(bad_ratio - 1.3) - 1)
                
                for (k in seq_along(bad_from)) {
                    new_guilt[bad_from[k]] <- new_guilt[bad_from[k]] + severity[k]
                    new_guilt[bad_to[k]] <- new_guilt[bad_to[k]] + severity[k]
                    # Strongly advise the MCMC engine to shrink this edge
                    e_exp_suggest[bad_from[k]] <- -1
                    e_exp_suggest[bad_to[k]] <- -1
                }
            }
        }
        
        # 6B. Large Edges (Force them to ~10 base units)
        if (length(idx_large) > 0) {
            target_L <- 7 * base_dist
            abs_wig <- 7 * weights$edge_wig

            # Calculate the deviation ratio (whether it's too big or too small)
            ratio <- pmax(edge_lens[idx_large] / target_L, target_L / edge_lens[idx_large])
            outliers <- ratio > (1 + weights$edge_wig)
            
            diff_units <- abs(edge_lens[idx_large] - target_L) / base_dist
            if (any(outliers)) {
                bad_ratio <- ratio[outliers]
                bad_diff <- diff_units[outliers]

                penalties <- sum(weights$edge_ci * weights$edge_large * (exp(bad_ratio - 1.2) - 1), weights$edge_ci * weights$edge_large * (exp((bad_diff - abs_wig) * 0.5) - 1)) / 2

                cost <- cost + sum(penalties)
                cost <- cost + sum(penalties)
                
                bad_from <- all_e_from[idx_large][outliers]
                bad_to <- all_e_to[idx_large][outliers]
                severity <- 0.05 * (exp(bad_ratio - 1.25) - 1)
                
                for (k in seq_along(bad_from)) {
                    new_guilt[bad_from[k]] <- new_guilt[bad_from[k]] + severity[k]
                    new_guilt[bad_to[k]] <- new_guilt[bad_to[k]] + severity[k]
                    
                    # Tell the engine exactly which way to go!
                    if (edge_lens[idx_large][outliers][k] > target_L) {
                        e_exp_suggest[bad_from[k]] <- -1
                        e_exp_suggest[bad_to[k]] <- -1
                    } else {
                        e_exp_suggest[bad_from[k]] <- 1
                        e_exp_suggest[bad_to[k]] <- 1
                    }
                }
            }
        }
        
        # 6C. Mid Edges (Normal Distribution Edge Squeeze - 75% CI)
        if (length(idx_mid) > 2) {
            mid_lens <- edge_lens[idx_mid]
            mean_L <- mean(mid_lens)
            sd_L <- sd(mid_lens)
            if (is.na(sd_L) || sd_L < 1e-6) sd_L <- 1e-6
            
            z_scores <- abs(mid_lens - mean_L) / sd_L
            outliers <- z_scores > 1.15
            
            if (any(outliers)) {
                outlier_z <- z_scores[outliers]
                edge_penalties <- weights$edge_ci * (exp(outlier_z - 1.15) - 1)
                cost <- cost + sum(edge_penalties)
                
                bad_from <- all_e_from[idx_mid][outliers]
                bad_to <- all_e_to[idx_mid][outliers]
                severity <- 0.01 * (exp(outlier_z - 1.15) - 1)
                
                for (k in seq_along(bad_from)) {
                    new_guilt[bad_from[k]] <- new_guilt[bad_from[k]] + severity[k]
                    new_guilt[bad_to[k]] <- new_guilt[bad_to[k]] + severity[k]
                    
                    if (mid_lens[outliers][k] > mean_L) {
                        e_exp_suggest[bad_from[k]] <- -1
                        e_exp_suggest[bad_to[k]] <- -1
                    } else {
                        e_exp_suggest[bad_from[k]] <- 1
                        e_exp_suggest[bad_to[k]] <- 1
                    }
                }
            }
        }
    }
    
    # 7. NEW: Starburst Beauty (Equalizes branch lengths on hubs)
    if (!is.null(starbursts) && length(starbursts) > 0) {
        for (sb_info in starbursts) {
            p_nodes <- sb_info$periphs
            lens <- sqrt((cx[sb_info$center] - cx[p_nodes])^2 + (cy[sb_info$center] - cy[p_nodes])^2)
            mu <- mean(lens)
            sigma <- sd(lens)
            
            if (!is.na(sigma) && sigma > 1e-6) {
                cv <- sigma / mu # Coefficient of variation
                if (cv > 0.05) { # Only penalize if variation is > 5%
                    cost <- cost + (weights$star_sd * (exp(cv * 10) - 1))
                    
                    for (k in seq_along(p_nodes)) {
                        new_guilt[p_nodes[k]] <- new_guilt[p_nodes[k]] + 1
                        
                        # Generate specific advice for the mutation engine!
                        if (lens[k] > mu + sigma*0.5) {
                            e_exp_suggest[p_nodes[k]] <- -1 # Tell it to shrink
                        } else if (lens[k] < mu - sigma*0.5) {
                            e_exp_suggest[p_nodes[k]] <- 1  # Tell it to expand
                        }
                    }
                }
            }
        }
    }
    
    return(list(cost = cost, guilt = new_guilt, e_exp_suggest = e_exp_suggest))
}


layout_metro_map <- function(
    graph, b = 1, g = 1, d = 0.5, shrink = 1, 
    base_r = 1, log_turn = 10, sb = 0.5,
    mutation_steps = "steps", step_log_base = 10, 
    expand_step = 0.5, max_layout_iters = 5000,
    seed = NULL, stopcost = 5, aspect_ratio = 1, explore_n = 5,
    record_history = FALSE, record_step = 20, step_threshold = 5
) {
    if (is.null(seed) && explore_n > 1) {
        message(sprintf("Exploration Phase: Testing %d random seeds...", explore_n))
        test_seeds <- floor(runif(explore_n, 1, 99999))
        best_seed <- test_seeds[1]
        best_score <- Inf
        
        for (s in test_seeds) {
            suppressMessages({
                test_g <- layout_metro_map(
                    graph = graph, b = b, g = g, d = d, shrink = shrink, 
                    base_r = base_r, log_turn = log_turn, sb = sb,
                    mutation_steps = mutation_steps, step_log_base = step_log_base, 
                    expand_step = expand_step, 
                    max_layout_iters = floor(max_layout_iters / 2),
                    seed = s, stopcost = stopcost, aspect_ratio = aspect_ratio,
                    explore_n = 1, record_history = FALSE, step_threshold = step_threshold
                )
            })
            min_c <- min(attr(test_g, "cost_curve"), na.rm = TRUE)
            message(sprintf("  Seed %d -> Estimated Cost: %.2f", s, min_c))
            
            if (min_c < best_score) {
                best_score <- min_c
                best_seed <- s
            }
        }
        message(sprintf("Exploration Complete! Proceeding with Best Seed: %d", best_seed))
        seed <- best_seed
    } else if (is.null(seed)) {
        seed <- floor(runif(1, 1, 99999))
    }

    set.seed(seed)
    
   # --------------------------------------------------------------------------
    # 1. Setup & Pre-computation
    # --------------------------------------------------------------------------
    nodes_df <- graph |> tidygraph::activate(nodes) |> tibble::as_tibble()
    if (!"freq" %in% colnames(nodes_df)) nodes_df$freq <- 1
    nodes_df$freq[is.na(nodes_df$freq)] <- 1 # FAIL-SAFE
    
    nodes_df$radius <- ifelse(nodes_df$freq == 0, 0.5 * base_r, 
                       ifelse(nodes_df$freq == 1, 1.0 * base_r, 
                       base_r * (1 + log(nodes_df$freq, base = log_turn))))
    nodes_df$radius[is.na(nodes_df$radius)] <- base_r # FAIL-SAFE
    
    edges_df <- graph |> tidygraph::activate(edges) |> tibble::as_tibble()
    
    if (!mutation_steps %in% colnames(edges_df)) {
        mut_steps <- rep(1, nrow(edges_df))
    } else {
        mut_steps <- suppressWarnings(as.numeric(edges_df[[mutation_steps]]))
        mut_steps[is.na(mut_steps) | mut_steps < 1] <- 1 # FAIL-SAFE
    }
    step_mult <- 1 + log(mut_steps, base = step_log_base)
    step_mult[is.na(step_mult)] <- 1 # FAIL-SAFE
    
    V <- nrow(nodes_df)
    E <- nrow(edges_df)
    adj_list <- igraph::as_adj_list(graph, mode = "all")
    
    edge_mat <- matrix(NA_integer_, V, V)
    edge_mat[cbind(edges_df$from, edges_df$to)] <- 1:E
    edge_mat[cbind(edges_df$to, edges_df$from)] <- 1:E
    
    skel_indices <- which(nodes_df$is_skeleton)
    main_axis_path <- integer(0)
    if (length(skel_indices) > 0) {
        skel_subgraph <- igraph::induced_subgraph(graph, skel_indices)
        longest_vpath <- igraph::get_diameter(skel_subgraph, directed = FALSE)
        main_axis_path <- skel_indices[as.numeric(longest_vpath)]
    }
    
    eff_anchor_idx <- if (length(main_axis_path) > 0) main_axis_path[which.max(nodes_df$node_score[main_axis_path])] else which.max(nodes_df$node_score)

    nn_pairs <- expand.grid(i = 1:V, j = 1:V)
    nn_pairs <- nn_pairs[nn_pairs$i < nn_pairs$j, ]
    nn_pairs$is_adj <- mapply(function(i, j) j %in% adj_list[[i]], nn_pairs$i, nn_pairs$j)
    nn_pairs <- nn_pairs[!nn_pairs$is_adj, ]
    nn_i <- nn_pairs$i; nn_j <- nn_pairs$j
    
    ee_pairs <- expand.grid(i = 1:E, j = 1:E)
    ee_pairs <- ee_pairs[ee_pairs$i < ee_pairs$j, ]
    ee_pairs <- ee_pairs[edges_df$from[ee_pairs$i] != edges_df$from[ee_pairs$j] &
                         edges_df$from[ee_pairs$i] != edges_df$to[ee_pairs$j] &
                         edges_df$to[ee_pairs$i] != edges_df$from[ee_pairs$j] &
                         edges_df$to[ee_pairs$i] != edges_df$to[ee_pairs$j], ]
    ee_from_i <- edges_df$from[ee_pairs$i]; ee_to_i <- edges_df$to[ee_pairs$i]
    ee_from_j <- edges_df$from[ee_pairs$j]; ee_to_j <- edges_df$to[ee_pairs$j]
                         
    ne_pairs <- expand.grid(n = 1:V, e = 1:E)
    ne_pairs <- ne_pairs[ne_pairs$n != edges_df$from[ne_pairs$e] & ne_pairs$n != edges_df$to[ne_pairs$e], ]
    ne_n <- ne_pairs$n; ne_from <- edges_df$from[ne_pairs$e]; ne_to <- edges_df$to[ne_pairs$e]

    all_e_from <- edges_df$from; all_e_to <- edges_df$to
    g_dist_matrix <- igraph::distances(graph, v = igraph::V(graph), to = igraph::V(graph))
    nn_gdist <- mapply(function(i, j) g_dist_matrix[i, j], nn_pairs$i, nn_pairs$j)
    ne_gdist <- mapply(function(n, u, v) min(g_dist_matrix[n, u], g_dist_matrix[n, v]), ne_pairs$n, edges_df$from[ne_pairs$e], edges_df$to[ne_pairs$e])

    periph_nodes <- which(nodes_df$is_peripheral)
    skel_nodes <- which(nodes_df$is_skeleton)
    starbursts <- list()
    for (sk in skel_nodes) {
        neighbors <- as.numeric(adj_list[[sk]])
        p_neighbors <- intersect(neighbors, periph_nodes)
        if (length(p_neighbors) > 4) {
            starbursts[[length(starbursts) + 1]] <- list(center = sk, periphs = p_neighbors)
        }
    }

    # --------------------------------------------------------------------------
    # 2. Stateful Layout Definitions
    # --------------------------------------------------------------------------
    state_spine_turns <- rep(0, V)   
    state_branch_twists <- rep(0, V) 
    state_edge_exp <- rep(0, V)      
    state_global_rot <- 0            
    
    r <- nodes_df$radius
    is_skel <- nodes_df$is_skeleton
    base_dist <- b * g
    
    # --------------------------------------------------------------------------
    # 3. Fast Coordinate Generator
    # --------------------------------------------------------------------------
    # --------------------------------------------------------------------------
    # 3. Fast Coordinate Generator
    # --------------------------------------------------------------------------
    .generate_coords <- function(sp_turns, br_twists, e_exps, global_rot) { 
        x <- rep(0, V); y <- rep(0, V)
        is_placed <- rep(FALSE, V)
        
        if (length(main_axis_path) > 0) {
            anchor_pos <- which(main_axis_path == eff_anchor_idx)
            is_placed[eff_anchor_idx] <- TRUE
            
            if (anchor_pos < length(main_axis_path)) {
                cur_ang <- 0
                for (i in (anchor_pos + 1):length(main_axis_path)) {
                    v <- main_axis_path[i]; u <- main_axis_path[i-1]
                    cur_ang <- cur_ang + sp_turns[v]
                    e_id <- edge_mat[u, v]
                    if (is.na(e_id)) e_id <- 1 # FAIL-SAFE
                    
                    dist <- (base_dist * (1 + e_exps[v]) * step_mult[e_id]) + r[u] + r[v]
                    if (is.na(dist)) dist <- base_dist # FAIL-SAFE
                    
                    x[v] <- x[u] + dist * cos(cur_ang)
                    y[v] <- y[u] + dist * sin(cur_ang)
                    is_placed[v] <- TRUE
                }
            }
            if (anchor_pos > 1) {
                cur_ang <- pi
                for (i in (anchor_pos - 1):1) {
                    v <- main_axis_path[i]; u <- main_axis_path[i+1]
                    cur_ang <- cur_ang + sp_turns[v]
                    e_id <- edge_mat[u, v]
                    if (is.na(e_id)) e_id <- 1 # FAIL-SAFE
                    
                    dist <- (base_dist * (1 + e_exps[v]) * step_mult[e_id]) + r[u] + r[v]
                    if (is.na(dist)) dist <- base_dist # FAIL-SAFE
                    
                    x[v] <- x[u] + dist * cos(cur_ang)
                    y[v] <- y[u] + dist * sin(cur_ang)
                    is_placed[v] <- TRUE
                }
            }
        } else {
            is_placed[eff_anchor_idx] <- TRUE
        }
        
        queue <- which(is_placed)
        q_idx <- 1
        
        while(q_idx <= length(queue)) {
            skel <- queue[q_idx]
            q_idx <- q_idx + 1
            
            neighbors <- as.numeric(adj_list[[skel]])
            unplaced <- neighbors[!is_placed[neighbors]]
            if (length(unplaced) == 0) next
            
            placed_neighbors <- neighbors[is_placed[neighbors]]
            used_angles <- numeric(0)
            
            for (pn in placed_neighbors) {
                ang <- atan2(y[pn] - y[skel], x[pn] - x[skel])
                if (is.na(ang)) ang <- 0 # FAIL-SAFE
                if (ang < 0) ang <- ang + 2 * pi
                used_angles <- c(used_angles, ang)
            }
            
            cardinals <- c(0, pi/2, pi, 3*pi/2)
            used_cardinals <- cardinals[sapply(cardinals, function(c) any(abs(c - used_angles) < 0.1 | abs(c - used_angles - 2*pi) < 0.1))]
            avail_cardinals <- setdiff(cardinals, used_cardinals)
            
            n <- length(unplaced)
            target_is_skel <- is_skel[unplaced]
            
            assigned_angles <- rep(NA_real_, n)
            assigned_stagger <- rep(1.0, n)
            ordered_unplaced_idx <- c(which(target_is_skel), which(!target_is_skel))
            
            for (idx in ordered_unplaced_idx) {
                if (length(avail_cardinals) > 0) {
                    assigned_angles[idx] <- avail_cardinals[1]
                    avail_cardinals <- avail_cardinals[-1]
                }
            }
            
            unassigned_idx <- which(is.na(assigned_angles))
            rem <- length(unassigned_idx)
            if (rem > 0) {
                quad_counts <- rep(floor(rem / 4), 4)
                if (rem %% 4 > 0) quad_counts[1:(rem %% 4)] <- quad_counts[1:(rem %% 4)] + 1
                curr_u <- 1
                for (q in 1:4) {
                    k <- quad_counts[q]
                    if (k > 0) {
                        start_ang <- (q - 1) * pi / 2
                        step <- (pi / 2) / (k + 1)
                        for (j in 1:k) {
                            assigned_angles[unassigned_idx[curr_u]] <- start_ang + j * step
                            assigned_stagger[unassigned_idx[curr_u]] <- if (k > 1) { 1 + 0.4 * (j %% 2) } else { 1.0 }
                            curr_u <- curr_u + 1
                        }
                    }
                }
            }
            
            for (i in seq_along(unplaced)) {
                target <- unplaced[i]
                
                angle <- assigned_angles[i] + br_twists[target] 
                stagger <- assigned_stagger[i]
                
                e_id <- edge_mat[skel, target]
                if (is.na(e_id)) e_id <- 1 # FAIL-SAFE
                
                grid_len <- ifelse(is_skel[target], base_dist * 1.5, base_dist) * (1 + e_exps[target]) * step_mult[e_id]
                base_len <- (grid_len * stagger) + r[skel] + r[target]
                if (is.na(base_len)) base_len <- base_dist # FAIL-SAFE
                
                x[target] <- x[skel] + (base_len * cos(angle))
                y[target] <- y[skel] + (base_len * sin(angle))
                is_placed[target] <- TRUE
                queue <- c(queue, target)
            }
        }
        
        if (global_rot %% (2*pi) != 0) {
            new_x <- x * cos(global_rot) - y * sin(global_rot)
            new_y <- x * sin(global_rot) + y * cos(global_rot)
            x <- new_x
            y <- new_y
        }
        return(list(x=x, y=y))
    }

    # --------------------------------------------------------------------------
    # 4. Simulated Annealing MCMC Loop
    # --------------------------------------------------------------------------
    message("Optimizing Topology (MCMC Bayesian Approach)...")
    
    best_cost <- Inf
    best_x <- rep(0, V); best_y <- rep(0, V)
    best_sp <- state_spine_turns     
    best_br <- state_branch_twists   
    best_ex <- state_edge_exp        
    best_rot <- state_global_rot     
    
    current_cost <- Inf
    T_temp <- 50000                  
    cooling_rate <- 0.996            
    
    node_guilt <- rep(1, V)
    patience <- 0                    
    cost.rec <- rep(NA_real_, max_layout_iters)
    
    weights_dial <- .get_layout_weights()
    e_exp_suggest_state <- rep(0, V)
    
    # NEW: Variables for tracking Animation History
    history_list <- list()
    current_x <- rep(0, V); current_y <- rep(0, V)
    
    for (iter in 1:max_layout_iters) {
        
        mut_v <- sample(1:V, 1, prob = node_guilt)
        
        prop_sp <- state_spine_turns
        prop_br <- state_branch_twists
        prop_ex <- state_edge_exp
        prop_rot <- state_global_rot 
        
        action <- sample(1:100, 1)
        if (action <= 5) {
            prop_rot <- prop_rot + sample(c(pi/2, -pi/2), 1)
        } else {
            action_node <- sample(1:3, 1)
            if (action_node == 1 && mut_v %in% main_axis_path) {
                prop_sp[mut_v] <- sample(c(0, pi/2, -pi/2), 1)
            } else if (action_node == 2 && !(mut_v %in% main_axis_path)) {
                prop_br[mut_v] <- sample(seq(0, 2*pi - pi/4, pi/4), 1)
            } else {
                if (e_exp_suggest_state[mut_v] != 0 && runif(1) < 0.7) {
                    prop_ex[mut_v] <- max(0, prop_ex[mut_v] + e_exp_suggest_state[mut_v])
                } else {
                    prop_ex[mut_v] <- max(0, prop_ex[mut_v] + sample(c(-1, 0, 1, 2), 1))
                }
            }
        }
        
        coords <- .generate_coords(prop_sp, prop_br, prop_ex, prop_rot) 
        
        res <- .calculate_graph_cost(
            cx = coords$x, cy = coords$y, r = r, V = V, sb = sb, b = b, prop_ex = prop_ex,
            ee_from_i = ee_from_i, ee_to_i = ee_to_i, ee_from_j = ee_from_j, ee_to_j = ee_to_j,
            nn_i = nn_i, nn_j = nn_j, nn_gdist = nn_gdist,
            ne_n = ne_n, ne_from = ne_from, ne_to = ne_to, ne_gdist = ne_gdist,
            aspect_ratio = aspect_ratio, all_e_from = all_e_from, all_e_to = all_e_to,
            is_skel = is_skel, starbursts = starbursts, weights = weights_dial,
            all_e_steps = mut_steps, step_threshold = step_threshold, base_dist = base_dist # NEW
        )
        
        cost <- res$cost
        new_guilt <- res$guilt
        
        # Simulated Annealing Acceptance
        if (cost < current_cost || exp((current_cost - cost) / T_temp) > runif(1)) {
            state_spine_turns <- prop_sp
            state_branch_twists <- prop_br
            state_edge_exp <- prop_ex
            state_global_rot <- prop_rot 
            
            current_cost <- cost
            node_guilt <- new_guilt
            e_exp_suggest_state <- res$e_exp_suggest 
            
            # Tracking current valid state for GIF
            current_x <- coords$x
            current_y <- coords$y
            
            if (cost < best_cost) {
                best_cost <- cost
                best_x <- coords$x  
                best_y <- coords$y
                
                best_sp <- prop_sp
                best_br <- prop_br
                best_ex <- prop_ex
                best_rot <- prop_rot 
                patience <- 0 
            }
        }
        
        # NEW: Record History exactly on the requested interval (and frame 1)
        if (record_history && (iter %% record_step == 0 || iter == 1)) {
            if (any(current_x != 0) || any(current_y != 0)) {
                history_list[[length(history_list) + 1]] <- list(
                    iter = iter, cost = current_cost, x = current_x, y = current_y
                )
            }
        }
        
        cost.rec[iter] <- cost
        T_temp <- T_temp * cooling_rate
        patience <- patience + 1 
        
        if (patience > 200) {
            state_spine_turns <- best_sp
            state_branch_twists <- best_br
            state_edge_exp <- best_ex
            state_global_rot <- best_rot 
            current_cost <- best_cost
            patience <- 0
            T_temp <- min(T_temp * 1.5, 50000) 
        }
        
        if (cost < stopcost && sum(prop_ex) == 0) break 
    }
    
    message(paste("Optimization complete. Final Graph Energy Cost:", round(best_cost, 2)))
    
    nodes_df$x <- best_x
    nodes_df$y <- best_y
    
    graph <- graph |>
        tidygraph::activate(nodes) |>
        dplyr::mutate(x = nodes_df$x, y = nodes_df$y, radius = nodes_df$radius)

    attr(graph, "seed") <- seed
    attr(graph, "cost_curve") <- cost.rec
    attr(graph, "history") <- history_list # NEW: Attach History for the Animator!
    
    return(graph)
}