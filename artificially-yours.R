# ============================================================
# Artificially Yours — Full Analysis Script
# 2 (Effort: Low/High) x 3 (AI Usage: 0%/50%/100%)
# Updated for final dataset column names
# ============================================================

# ---- PACKAGES -------------------------------------------
packages <- c("tidyverse", "psych", "car", "emmeans",
              "effectsize", "ggplot2", "patchwork", "broom",
              "rstatix", "knitr", "kableExtra")

installed <- packages %in% rownames(installed.packages())
if (any(!installed)) install.packages(packages[!installed])
lapply(packages, library, character.only = TRUE)


# ---- LOAD & INITIAL CLEAN -------------------------------

df_raw <- read_csv("~/Downloads/artificially-yours-final (3).csv") 

df <- df_raw %>%
  rename(
    minutes_spent   = `Minutes Spent`,
    program_version = `Program Version`
  ) %>%
  dplyr::select(
    Run, minutes_spent, finished, program_version,
    AI_usage, Effort,
    pre_connection, post_connection,
    authenticity, quality, appreciated,
    allocation, time_investment, AI_reciprocity,
    AI_familiarity, AI_use_daily,
    attention_check_1, attention_check_2,
    age, gender, householdIncome,
    participant_id, assignment_id
  )

cat("Raw rows:", nrow(df), "\n")


# ---- EXCLUSIONS -----------------------------------------

df_complete <- df %>% filter(finished == 1)
cat("After completion filter:", nrow(df_complete), "\n")

df_clean <- df_complete %>%
  mutate(
    ac1_pass = attention_check_1 == "A few months",
    ac2_pass = attention_check_2 == "Genuinely listening to everyone's input",
    ac_pass  = ac1_pass & ac2_pass
  )

cat("AC1 failures:", sum(!df_clean$ac1_pass, na.rm = TRUE), "\n")
cat("AC2 failures:", sum(!df_clean$ac2_pass, na.rm = TRUE), "\n")
cat("Either AC failure:", sum(!df_clean$ac_pass, na.rm = TRUE), "\n")

df_clean <- df_clean %>% filter(ac_pass)
cat("After attention check exclusions:", nrow(df_clean), "\n")

# Inspect completion time distribution before applying cutoff
# ggplot(df_clean, aes(x = minutes_spent)) +
#   geom_histogram(binwidth = 0.25, fill = "steelblue", color = "white") +
#   geom_vline(xintercept = 1.5, color = "red", linetype = "dashed") +
#   labs(title = "Completion Time Distribution",
#        subtitle = "Red line = proposed speeder cutoff (1.5 min)",
#        x = "Minutes Spent", y = "Count") +
#   theme_minimal()

#speed_threshold <- 1.5  # adjust based on distribution
#df_clean <- df_clean %>% filter(minutes_spent >= speed_threshold)
#cat("After speeder exclusions:", nrow(df_clean), "\n")
#n=114 left

df_clean <- df_clean %>%
  mutate(
    AI_usage       = factor(AI_usage, levels = c("0%", "50%", "100%")),
    Effort         = factor(Effort,   levels = c("Low", "High")),
    AI_reciprocity = factor(AI_reciprocity, levels = c("No", "Yes")),
    AI_reciprocity_bin = as.integer(AI_reciprocity == "Yes")
  )

cat("\nFinal N by condition:\n")
print(table(df_clean$AI_usage, df_clean$Effort))



# ---- INTERACTION PLOTS ----
  plot_interaction <- function(dv, data) {
  # Get p-value for interaction to annotate title
  model  <- lm(as.formula(paste(dv, "~ AI_usage * Effort")), data = data)
  aov_t3 <- Anova(model, type = "III")
  
  # Helper to format p-values consistently
  fmt_p <- function(p) {
    if (p < .001) return("p < .001 ***")
    stars <- case_when(p < .01 ~ " **", p < .05 ~ " *", TRUE ~ " ns")
    paste0("p = ", sub("^0", "", sprintf("%.3f", p)), stars)
  }
  
  p_ai    <- aov_t3["AI_usage",          "Pr(>F)"]
  p_eff   <- aov_t3["Effort",            "Pr(>F)"]
  p_int   <- aov_t3["AI_usage:Effort",   "Pr(>F)"]
  
  subtitle_text <- paste0(
    "AI: ", fmt_p(p_ai),
    "   Effort: ", fmt_p(p_eff),
    "   Interaction: ", fmt_p(p_int)
  )
  
  plot_data <- data %>%
    group_by(AI_usage, Effort) %>%
    summarise(
      mean = mean(.data[[dv]], na.rm = TRUE),
      se   = sd(.data[[dv]], na.rm = TRUE) / sqrt(n()),
      .groups = "drop"
    )
  
  dv_labels <- c(
    "authenticity"    = "Authenticity",
    "quality"         = "Quality",
    "appreciated"     = "Appreciated",
    "allocation"      = "Allocation",
    "time_investment" = "Time Investment",
    "post_connection" = "Post-Connection"
  )
  title_label <- dv_labels[dv]
  
  ggplot(plot_data, aes(x = AI_usage, y = mean,
                        color = Effort, group = Effort)) +
    geom_line(linewidth = 1) +
    geom_point(size = 3) +
    geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.1) +
    scale_color_manual(values = c("Low" = "#0096c7", "High" = "#272ba4"),
                       labels = c("Low (20 sec)", "High (20 min)")) +
    labs(
      title    = title_label,
      subtitle = paste(subtitle_text),
      x        = "AI Usage (%)",
      y        = title_label,
      color    = "Effort"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title    = element_text(face = "bold", color = "#1B2A4A"),
      plot.subtitle = element_text(size = 9, color = "#94A3B8"),
      legend.position = "bottom"
    )
}

interaction_plots <- lapply(dvs, plot_interaction, data = df_clean)
names(interaction_plots) <- dvs

chart_interactions <- wrap_plots(interaction_plots, ncol = 2) +
  plot_annotation(
    title    = "AI Usage × Effort Interaction Plots",
    subtitle = "All dependent variables · Error bars = ±1 SE",
    caption  = paste0("N = ", nrow(df_clean)),
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 15, color = "#1B2A4A"),
      plot.subtitle = element_text(size = 11, color = "#94A3B8"),
      plot.caption  = element_text(size = 9, color = "#94A3B8", face = "italic")
    )
  )

print(chart_interactions)
ggsave("chart_interactions_all_dvs.png", chart_interactions,
       width = 12, height = 16, dpi = 200, bg = "white")
cat("Saved: chart_interactions_all_dvs.png\n")



# ---- BAR PLOT PREP ------------------------
dvs <- c("authenticity", "quality", "appreciated", "post_connection",
         "allocation", "time_investment")

# ── Shared theme ─────────────────────────────────────────────
theme_ay <- function(base_size = 13) {
  theme_minimal(base_size = base_size) %+replace%
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 2,
                                      color = "#1B2A4A", margin = margin(b = 4)),
      plot.subtitle    = element_text(size = base_size - 2, color = "#6B7280",
                                      margin = margin(b = 10)),
      plot.caption     = element_text(size = 9, color = "#9CA3AF", hjust = 0,
                                      face = "italic"),
      axis.title       = element_text(size = base_size - 1, color = "#374151"),
      axis.text        = element_text(size = base_size - 2, color = "#374151"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_line(color = "#E5E7EB", linewidth = 0.4),
      legend.position    = "top",
      legend.title       = element_text(face = "bold", size = base_size - 1),
      strip.text         = element_text(face = "bold", color = "white",
                                        size = base_size - 1),
      strip.background   = element_rect(fill = "#1B2A4A", color = NA),
      plot.background    = element_rect(fill = "white", color = NA),
      panel.background   = element_rect(fill = "#F7F5F0", color = NA)
    )
}

COL_EFF <- c("Low"  = "#75dfff", "High" = "#272ba4")
N_note  <- paste0("N = ", nrow(df_clean), "  ·  Data collection in progress.")

# ── Helper: cell means + 95% CI ──────────────────────────────
cell_stats <- function(dv) {
  df_clean %>%
    group_by(AI_usage, Effort) %>%
    summarise(
      M  = mean(.data[[dv]], na.rm = TRUE),
      SD = sd(.data[[dv]],   na.rm = TRUE),
      n  = n(),
      SE = SD / sqrt(n),
      CI = qt(0.975, df = n - 1) * SE,
      .groups = "drop"
    )
}

# ── Helper: single DV bar chart ───────────────────────────────
make_dv_chart <- function(dv, title, subtitle, ytitle,
                          ylims = NULL, show_zero_line = FALSE) {
  dat <- cell_stats(dv)
  if (is.null(ylims)) {
    pad   <- diff(range(c(dat$M - dat$CI, dat$M + dat$CI))) * 0.18
    ylims <- c(min(dat$M - dat$CI) - pad, max(dat$M + dat$CI) + pad)
  }
  p <- ggplot(dat, aes(x = AI_usage, y = M, fill = Effort)) +
    geom_col(position = position_dodge(width = 0.65), width = 0.55) +
    geom_errorbar(aes(ymin = M - CI, ymax = M + CI),
                  position = position_dodge(width = 0.65),
                  width = 0.18, color = "#374151", linewidth = 0.6) +
    geom_text(aes(label = round(M, 1),
                  vjust = ifelse(M >= 0, -0.55, 1.45)),
              position = position_dodge(width = 0.65),
              size = 3.5, fontface = "bold", color = "#1B2A4A") +
    scale_fill_manual(values = COL_EFF,
                      labels = c("Low (20 sec)", "High (20 min)")) +
    scale_y_continuous(limits = ylims, breaks = pretty(ylims, n = 6)) +
    labs(title = title, subtitle = subtitle,
         x = "AI Usage (%)", y = ytitle, fill = "Effort", caption = N_note) +
    theme_ay()
  if (show_zero_line)
    p <- p + geom_hline(yintercept = 0, color = "#6B7280",
                        linewidth = 0.5, linetype = "dashed")
  p
}

# ---- BAR PLOTS ----
chart_auth <- make_dv_chart("authenticity",
                            "Authenticity by AI Usage × Effort",
                            "Higher = feels more authentic  ·  Scale 0–10",
                            "Mean Authenticity (0–10)", ylims = c(0, 11))
print(chart_auth)
ggsave("A1_authenticity.png", chart_auth, width=7, height=5, dpi=200, bg="white")

chart_qual <- make_dv_chart("quality",
                            "Quality by AI Usage × Effort",
                            "Higher = rated higher quality  ·  Scale 0–10",
                            "Mean Quality (0–10)", ylims = c(0, 11))
print(chart_qual)
ggsave("A2_quality.png", chart_qual, width=7, height=5, dpi=200, bg="white")

chart_appr <- make_dv_chart("appreciated",
                            "Felt Appreciated by AI Usage × Effort",
                            "Higher = felt more appreciated  ·  Scale 0–10",
                            "Mean Appreciated (0–10)", ylims = c(0, 11))
print(chart_appr)
ggsave("A3_appreciated.png", chart_appr, width=7, height=5, dpi=200, bg="white")

chart_alloc <- make_dv_chart("allocation",
                             "Lunch Allocation by AI Usage × Effort",
                             "Positive = spend time with coworker  ·  Negative = spend time working",
                             "Score (−100 to +100)", ylims = c(-80, 60), show_zero_line = TRUE)
print(chart_alloc)
ggsave("A4_allocation.png", chart_alloc, width=7, height=5, dpi=200, bg="white")

chart_time <- make_dv_chart("time_investment",
                            "Time Investment by AI Usage × Effort",
                            "Minutes participant would spend writing a response  ·  Scale 0–30",
                            "Minutes", ylims = c(0, 18))
print(chart_time)
ggsave("A5_time_investment.png", chart_time, width=7, height=5, dpi=200, bg="white")

chart_post <- make_dv_chart("post_connection",
                            "Post-Connection Change by AI Usage × Effort",
                            "Change from baseline  ·  Positive = more connected  ·  Scale −10 to +10",
                            "Mean Change in Connection", ylims = c(-4, 7), show_zero_line = TRUE)
print(chart_post)
ggsave("A6_post_connection.png", chart_post, width=7, height=5, dpi=200, bg="white")


# ---- POST CONNECTION CHANGE DISTRIBUTIONS ----
post_hist <- df_clean %>%
  mutate(
    Condition = factor(
      paste0("AI: ", AI_usage, "\nEffort: ", Effort),
      levels = c(
        "AI: 0%\nEffort: High",  "AI: 50%\nEffort: High",  "AI: 100%\nEffort: High",
        "AI: 0%\nEffort: Low",   "AI: 50%\nEffort: Low",   "AI: 100%\nEffort: Low"
      )
    )
  )

cell_means <- cell_stats("post_connection") %>%
  mutate(
    Condition = factor(
      paste0("AI: ", AI_usage, "\nEffort: ", Effort),
      levels = c(
        "AI: 0%\nEffort: High",  "AI: 50%\nEffort: High",  "AI: 100%\nEffort: High",
        "AI: 0%\nEffort: Low",   "AI: 50%\nEffort: Low",   "AI: 100%\nEffort: Low"
      )
    )
  )

chart_post_hist <- ggplot(post_hist, aes(x = post_connection, fill = Effort)) +
  geom_histogram(binwidth = 1, color = "white", boundary = -0.5) +
  geom_vline(data = cell_means,
             aes(xintercept = M),
             color = "#1B2A4A", linewidth = 0.9, linetype = "dashed") +
  geom_text(data = cell_means,
            aes(x = M, y = Inf, label = paste0("M=", round(M, 1))),
            vjust = 1.5, hjust = -0.15,
            size = 3.2, fontface = "bold", color = "#1B2A4A") +
  scale_fill_manual(values = COL_EFF,
                    labels = c("Low (20 sec)", "High (20 min)")) +
  scale_x_continuous(breaks = seq(-10, 10, 2)) +
  facet_wrap(~ Condition, ncol = 3) +
  labs(
    title    = "Post-Connection Change — Distribution by Condition",
    subtitle = "Top row = High Effort  ·  Bottom row = Low Effort  ·  Dashed line = cell mean",
    x        = "Change in Connection (post − pre)",
    y        = "Count",
    fill     = "Effort",
    caption  = N_note
  ) +
  theme_ay() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "#E5E7EB", linewidth = 0.4)
  )

print(chart_post_hist)
ggsave("post_connection_histograms.png", chart_post_hist,
       width = 11, height = 7, dpi = 200, bg = "white")


### AI 100%:Low Effort Tabulation
df_clean %>%
  filter(AI_usage == "100%", Effort == "Low") %>%
  summarise(
    n_total   = n(),
    n_negative = sum(post_connection < 0,  na.rm = TRUE),
    n_zero     = sum(post_connection == 0, na.rm = TRUE),
    n_positive = sum(post_connection > 0,  na.rm = TRUE),
    pct_negative = round(n_negative / n_total * 100, 1),
    pct_zero     = round(n_zero     / n_total * 100, 1),
    pct_positive = round(n_positive / n_total * 100, 1)
  )


# ---- SIGNIFICANCE TESTS ----
cat("\n", strrep("=",60), "\n")
cat("SECTION 6: FULL RESULTS SUMMARY TABLE\n")
cat(strrep("=",60), "\n\n")

full_results <- map_dfr(dvs, function(dv) {
  m       <- lm(as.formula(paste(dv, "~ AI_usage * Effort")), data = df_clean)
  a       <- Anova(m, type = "III")
  eta_out <- eta_squared(m)
  effects <- c("AI_usage", "Effort", "AI_usage:Effort")
  map_dfr(effects, function(eff) {
    eta <- if (is.data.frame(eta_out)) {
      eta_out[eta_out$Parameter == eff,
              grep("Eta2", names(eta_out))[1]] %>%
        as.numeric() %>% round(3)
    } else {
      round(as.numeric(eta_out[eff]), 3)
    }
    tibble(
      DV     = dv,
      Effect = eff,
      F      = paste0(round(a[eff, "F value"], 2), " (",
                      a[eff, "Df"], ",", a["Residuals", "Df"], ")"),
      p      = round(a[eff, "Pr(>F)"], 4),
      sig    = case_when(p<.001~"***", p<.01~"**", p<.05~"*", TRUE~"ns"),
      eta2   = eta
    )
  })
})

print(full_results, n = Inf)
write_csv(full_results, "full_anova_results.csv")
cat("Saved: full_anova_results.csv\n")

pval_heat <- full_results %>%
  mutate(
    DV     = factor(DV, levels=dvs,
                    labels=c("Authenticity","Quality","Appreciated",
                             "Allocation","Time Invest.","Post-Conn.")),
    Effect = factor(Effect,
                    levels=c("AI_usage","Effort","AI_usage:Effort"),
                    labels=c("AI Usage\n(main)","Effort\n(main)","AI × Effort\n(interaction)"))
  )

chart_pval <- ggplot(pval_heat, aes(x=Effect, y=fct_rev(DV), fill=p)) +
  geom_tile(color="white", linewidth=0.8) +
  geom_text(aes(label=paste0(sig,"\np=",p)),
            size=3.3, lineheight=0.9, color="#1B2A4A", fontface="bold") +
  scale_fill_gradient2(low="#1B2A4A", mid="#F7F5F0", high="#E5E7EB",
                       midpoint=0.05, limits=c(0,0.5),
                       name="p-value",
                       guide=guide_colorbar(barwidth=8, barheight=0.6)) +
  labs(title    = "Significance Heatmap — All DVs × All Effects",
       subtitle = "Darker = more significant  ·  *** <.001  ** <.01  * <.05  . <.10",
       x=NULL, y=NULL, caption=N_note) +
  theme_ay() +
  theme(panel.grid   = element_blank(),
        panel.background = element_rect(fill="white",color=NA),
        legend.position  = "bottom",
        axis.text.x  = element_text(size=10, lineheight=0.85),
        axis.text.y  = element_text(size=11, face="bold"))
print(chart_pval)
ggsave("S6_significance_heatmap.png", chart_pval,
       width=8, height=7, dpi=200, bg="white")
cat("Saved: S6_significance_heatmap.png\n")
