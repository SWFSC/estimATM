# Get acoustic proportions for mapping
clf.combo <- clf

# Add nearshore proportions
if(exists("clf.ns")) {
  clf.combo <- bind_rows(clf.combo, clf.ns)
}

# Add offshore proportions
if(exists("clf.os")) {
  clf.combo <- bind_rows(clf.combo, clf.os)
}

# Remove duplicated rows, like when haul or haul cluster data area used 
# in the nearshore region
clf.combo <- distinct(clf.combo)

# Get all species present in the survey area
pie.spp.combo <- sort(unique(c(pie.spp, pie.spp.ns)))

# Format positive clusters for plotting
acoustic.prop.indiv.combo <- clf.combo %>%
  filter(!is.na(CPS.wg)) %>% 
  select(cluster, lat, long, prop.anch, prop.jack, prop.her,
         prop.mack, prop.rher, prop.sar, prop.smelt, sample.type) %>% 
  replace(. == 0, 0.0000001) %>%
  project_df(to = crs.proj) 

# Subset empty clusters
cluster.zero.combo <- clf.combo %>% 
  filter(is.na(CPS.wg))

# Create trawl figure
acoustic.prop.cluster.combo.final <- base.map +
  # Plot transects data
  geom_sf(data = transects.sf, size = 0.5, colour = "gray70", 
          alpha = 0.75, linetype = "dashed") +
  # plot ship track data
  geom_sf(data = nav.paths.sf, colour = "gray50", size = 0.5, alpha = 0.5) +
  # Plot trawl pies
  geom_scatterpie(data = acoustic.prop.indiv.combo, 
                  aes(X, Y, group = cluster, r = pie.radius,
                      colour = sample.type),
                  cols = pie.cols.prop[names(pie.cols.prop) %in% pie.spp.combo],
                  alpha = 0.8) +
  # Plot empty trawl locations
  geom_point(data = cluster.zero.combo, aes(X, Y),
             size = 3, shape = 21, fill = 'black', colour = 'white') +
  # Configure pie fill colors
  scale_fill_manual(name = 'Species',
                    labels = unname(pie.labs[names(pie.labs) %in% pie.spp.combo]),
                    values = unname(pie.colors[names(pie.colors) %in% pie.spp.combo])) +
  # Configure pie outline colors
  scale_colour_manual(name = "Sample type", 
                      labels = c("Pseudo set", "Purse seine", "Trawl"),
                      values = c("Pseudo set" = pseudo.color,
                                 "Purse seine" = seine.color, 
                                 "Trawl" = trawl.color),
                      guide = "none") +
  coord_sf(crs = crs.proj, 
           xlim = unname(c(map.bounds["xmin"], map.bounds["xmax"])), 
           ylim = unname(c(map.bounds["ymin"], map.bounds["ymax"])))

if (doc.name == "simulateBiomass.Rmd") {
  # Save nasc plot
  ggsave(acoustic.prop.cluster.combo.final,
         filename = here("Simulation/Figs/fig_trawl_acoustic_proportion_cluster_combo.png"),
         width = map.width, height = map.height) 
  
} else {
  # Save nasc plot
  ggsave(acoustic.prop.cluster.combo.final,
         filename = here("Figs/fig_trawl_acoustic_proportion_cluster_combo.png"),
         width = map.width, height = map.height) 
}
