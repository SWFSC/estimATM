# Code to create pseudo sets given a set of locations and a corresponding hlf/clf file
# Read pseudo set file -----------------------------------------------------------------
sets.pseudo <- read_csv(seine.pseudo.name) %>%
  arrange(datetime) %>% 
  # Create new cluster/haul numbers
  mutate(cluster = max(clf.ns$cluster) + as.numeric(as.factor(id)),
         sample.type = "Pseudo set") %>%
  project_df(to = crs.proj) 

# Match pseudo sets to nearest trawl haul and cluster ----------------------------------
set.match <- sets.pseudo %>% 
  st_as_sf(coords = c("long","lat"), crs = crs.geog)

# Get cluster/haul data to match with nearest pseudo set
## Only include trawl data to avoid matching with the problematic data
clf.match <- super.clusters.ns %>% 
  st_as_sf(coords = c("long","lat"), crs = crs.geog) %>% 
  filter(sample.type == "Trawl")

# Find nearest cluster ----------------------------
# Returns a vector of nearest clusters
nearest.pseudo.cluster <- st_nearest_feature(set.match, clf.match)

# Expand clf to match nasc ------------------------
pseudo.cluster.sp <- clf.match[nearest.pseudo.cluster, ] %>% 
  select(geometry) %>% 
  as_Spatial()

# Make pseudo sets sp
# Removing the other data (i.e., only retaining the geometry) decreases the size 50-fold
set.match.sp <- set.match %>% 
  select(geometry) %>% 
  as_Spatial()

# Compute distances with {geosphere}
## Must be done in WGS84 projection
set.match <- set.match %>% 
  mutate(pseudo.cluster = clf.match$cluster[nearest.pseudo.cluster],
         pseudo.cluster.distance = distGeo(set.match.sp, pseudo.cluster.sp)*0.000539957)  

# Remove geometry
set.match <- st_set_geometry(set.match, NULL) 

# Add clusters and cluster distances to nasc
sets.pseudo <- sets.pseudo %>% 
  bind_cols(select(set.match, pseudo.cluster, pseudo.cluster.distance))

# Add cluster and haul info to each pseudo set
clf.ns.pseudo <- sets.pseudo %>% 
  select(cluster, sample.type, long, lat, X, Y, pseudo.cluster) %>% 
  left_join(select(clf.ns, -(sample.type:Y)), by = c("pseudo.cluster" = "cluster")) 

# # Combine clf, hlf, and pseudo sets 
# clf.ns <- clf.ns %>%
#   bind_rows(clf.ns.pseudo) %>%
#   select(-pseudo.cluster)
# 
# # Visually inspect matching, species proportions, etc.
# clf.ns.sf <- st_as_sf(clf.ns, coords = c("long","lat"), crs = 4326)
# # mapview(clf.ns.sf, zcol = "sample.type")

# Filter lf.final to only include clusters in the pseudo set list
# Then, update cluster numbers to use the pseudo sets
# load(here("Output/cluster_length_frequency_tables.Rdata"))
lf.pseudo.ns <- lf.final %>% 
  # Rename haul to cluster, since matching is done on individual hauls in this case
  select(-cluster) %>% 
  rename(pseudo.cluster = haul) %>% 
  filter(pseudo.cluster %in% unique(sets.pseudo$pseudo.cluster)) %>% 
  left_join(select(sets.pseudo, pseudo.cluster, cluster)) %>% 
  select(cluster, everything(), -pseudo.cluster) %>% 
  arrange(scientificName, cluster, lf.labels) %>%
  mutate(sample.type = "Pseudo set")

# # Add pseudo set lf to lf.final.ns
# lf.final.ns <- lf.final.ns %>% 
#   bind_rows(lf.pseudo.ns) %>% 
#   arrange(scientificName, cluster, lf.labels)

# Combine super clusters from the core and nearshore regions
super.clusters.pseudo <- sets.pseudo %>% 
  select(cluster, sample.type, long, lat, X, Y)

# Calculate length frequencies for each species and pseudo set cluster --------------------
# Create a list for storing final species-specific cluster results
cluster.final.pseudo <-  list() 
lf.final.pseudo      <-  data.frame() 

# Subset lengths to include only species present in pseudo sets
lengths.pseudo <- lengths  %>% 
  select(-cluster) %>% 
  rename(cluster = haul)

# For each species, calculate length frequencies, combine with clf, and write final file
for (i in cps.spp.ns) {
  # Create a data frame for results
  lf.df.pseudo <- data.frame()
  
  for (ii in unique(sets.pseudo$cluster)) {
    # Get haul corresponding to pseudo.hull[ii]
    cluster.pseudo <- sets.pseudo$pseudo.cluster[sets.pseudo$cluster == ii]
    # Subset specimen data by species and trawl cluster
    lengths.sub <- droplevels(filter(lengths.pseudo, scientificName == i & cluster == cluster.pseudo))
    # Define length bins
    lf.breaks <- seq(length.min - 0.5, length.max$sl[length.max$species == i] + 0.5, 1)
    lf.labels <- seq(length.min, length.max$sl[length.max$species == i], 1)
    
    # Calculate the proportion (histogram density) of individuals in each size class
    # Setting right = F includes X.5 in the lower class (e.g., 14.5 = 14, 14.6 = 15)
    # Length inputs are native lengths (i.e., SL for sardine and anchovy, FL for herring and mackerels)
    if (i %in% c("Sardinops sagax", "Engraulis mordax")) {
      f <- hist(lengths.sub$standardLength_mm/10, breaks = lf.breaks, plot = FALSE, right = TRUE)$density      
    } else if (i %in% c("Scomber japonicus", "Trachurus symmetricus", "Clupea pallasii", 
                        "Etrumeus acuminatus", "Allosmerus elongatus")) {
      f <- hist(lengths.sub$forkLength_mm/10, breaks = lf.breaks, plot = FALSE, right = TRUE)$density        
    }
    
    # Replace NaN values with zeros (i.e., when no specimens present in a given cluster/haul)
    f[is.nan(f)] <- 0
    
    # Create a vector of size class
    lf.bin <- lf.breaks[1:length(lf.breaks) - 1]
    # Add results to data frame
    lf.df.pseudo <- rbind(lf.df.pseudo, data.frame(cluster = ii, lf.bin, lf.labels, f))
  }
  
  # Replace NaN values with zeros
  lf.df.pseudo$f[is.nan(lf.df.pseudo$f)] <- 0
  
  # Get estimated numbers of individuals for each haul
  n.summ.haul.pseudo <- data.frame()
  
  for (jj in unique(sets.pseudo$cluster)){
    # jj = 167
    n.summ.haul.jj <- n.summ.haul %>% 
      ungroup() %>% 
      select(-cluster) %>% 
      rename(cluster = haul) %>% 
      filter(scientificName == i,
             cluster == sets.pseudo$pseudo.cluster[sets.pseudo$cluster == jj]) %>% 
      mutate(cluster = jj)
    
    # Create df for species with no catch present
    if (nrow(n.summ.haul.jj) == 0){
      n.summ.haul.jj <- data.frame(
        scientificName = i,
        cluster = jj,
        num = 0)
    }
    
    n.summ.haul.pseudo <- rbind(n.summ.haul.pseudo, n.summ.haul.jj)
  }
  
  # Add estimated total number of individuals in each cluster (based on subsample weight) 
  # to the length frequency data frame
  lf.df.pseudo <- left_join(lf.df.pseudo, n.summ.haul.pseudo) %>% 
    rename(spp.num = num) %>% 
    replace_na(list(spp.num = 0)) %>%
    mutate(counts = f * spp.num,
           sample.type = "Pseudo set") 
  
  # Combine length frequency data for plotting later
  lf.final.pseudo <- bind_rows(lf.final.pseudo, lf.df.pseudo)
  
  if (nrow(lf.df.pseudo) > 0) {
  # Reshape data frame by cluster for adding to clf
  lf.table <- pivot_wider(lf.df.pseudo, id_cols = cluster, names_from = lf.labels, 
                          values_from = counts, values_fn = sum) %>% 
    rowwise(cluster) %>%
    mutate('(all)' = sum(c_across(all_of(lf.labels)))) %>% 
    arrange(cluster)
  
  # Convert counts to relative frequencies
  lf.table[ ,2:ncol(lf.table)] <- lf.table[ , 2:ncol(lf.table)]/lf.table$`(all)`

  # Rename columns
  names(lf.table)[2:ncol(lf.table)] <- paste0("L",names(lf.table)[2:ncol(lf.table)])
  
  # Replace NA values with zeros
  lf.table[is.na(lf.table)] <- 0
  
  # Add length frequencies for each species to clf for final analysis
  clf.pseudo.final <- left_join(clf.ns.pseudo, lf.table, by = 'cluster') %>% 
    select(-pseudo.cluster)
  
  # Add the species name to clf (for plotting)
  clf.pseudo.final$species <- i
  
  # Write final data frame to .csv for each species
  write_csv(clf.pseudo.final,
            file = paste0(here("Output/cluster_length_frequency_pseudo_"), 
                          i, "_",survey.name, ".csv"))
  
  # Add species-specific results to list of results
  cluster.final.pseudo[[i]] <- clf.pseudo.final
  
  # Plot length frequencies by species and cluster
  lf.plot.pseudo <- ggplot(lf.df.pseudo, aes(lf.labels, counts)) + geom_bar(stat = 'identity') + 
    facet_wrap(~cluster, scales = 'free_y') + theme_bw() + 
    xlab("Standard length (cm)") + ylab("Counts") + ggtitle(i)
  
  # Save plot
  ggsave(lf.plot.pseudo, 
         filename = paste0(here("Figs/fig_cluster_length_frequency_pseudo_"), i, ".png"),
         height = 7, width = 10)
  }
}

# Calculate cluster length frequencies for pseudo set data ---------------
# Calculate numeric abundance by species and set
n.summ.pseudo <- n.summ.haul %>% 
  ungroup() %>% 
  select(-cluster) %>%
  rename(pseudo.cluster = haul) %>%
  left_join(select(sets.pseudo, pseudo.cluster, cluster)) %>% 
  filter(cluster %in% sets.pseudo$cluster) %>% 
  mutate(sample.type = "Pseudo set") %>% 
  select(-pseudo.cluster)

# Summarise weights and sigmas by haul
l.summ.pseudo <- l.summ.haul %>%
  ungroup() %>% 
  select(-cluster) %>%
  rename(cluster = haul) %>%
  filter(cluster %in% sets.pseudo$pseudo.cluster) %>% 
  select(scientificName, cluster, everything()) %>% 
  arrange(scientificName, cluster)
  
# # Save updated objects
# save(n.summ.pseudo, l.summ.pseudo,
#      file = here("Output/seine_summaries_pseudo.Rdata"))
# save(cluster.final.pseudo,
#      file = here("Output/cluster_length_frequency_all_pseudo.Rdata"))
# save(lf.final.pseudo,
#      file = here("Output/cluster_length_frequency_tables_pseudo.Rdata"))
