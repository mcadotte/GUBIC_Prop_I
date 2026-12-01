# Run from the project R directory.
library(ggplot2)
library(patchwork)
library(reshape2)
#dir.create("out", showWarnings = FALSE)



# Keep city–species pairs with at least one urban record, including singletons.
urban_rows <- which(records$n_records_urban > 0)
records_urb <- records[urban_rows, ]
records_urb$n_records_buffer_5km <- NULL

# Count distinct urban taxa 
#intro
length(unique(records_urb$accepted_taxon_name_binomial[
  !is.na(records_urb$status_glonaf_gbif)]))
#native
length(unique(records_urb$accepted_taxon_name_binomial[
  is.na(records_urb$status_glonaf_gbif)]))

# Cities with no positive urban count have no effort estimate.
urban_record_totals <- aggregate(
  list(tot.records = records_urb$n_records_urban),
  by = list(ID_HDC_G0_2 = records_urb$ID_HDC_G0_2),
  FUN = sum)

city_index <- match(city$ID_HDC_G0_2, urban_record_totals$ID_HDC_G0_2)

city_summary <- data.frame(
  ID_HDC_G0_2 = city$ID_HDC_G0_2,
  pop = city$POP_2015,
  gdp = city$gdp_md_est_2016,
  continent = city$continent,
  not_in_glonaf = city$nsp_not_in_GloNAF,
  intro = city$nsp_naturalized_GloNAF,
  tot.records = urban_record_totals$tot.records[city_index])

city_summary$tot.spp <- city_summary$not_in_glonaf + city_summary$intro
city_summary$Prop.I <- with(city_summary, ifelse(tot.spp > 0, intro / tot.spp, NA_real_))

#getting averages
mean(city_summary$tot.spp,na.rm=TRUE)
sd(city_summary$tot.spp,na.rm = TRUE)

mean(city_summary$tot.records,na.rm = TRUE)
sd(city_summary$tot.records,na.rm = TRUE)


mean(city_summary$Prop.I,na.rm = TRUE)
sd(city_summary$Prop.I,na.rm = TRUE)


#continental means
tapply(city_summary$Prop.I,city_summary$continent,mean,na.rm=TRUE)
#SD
tapply(city_summary$Prop.I,city_summary$continent,sd,na.rm=TRUE)

PI_hist<-ggplot(city_summary, aes(x = Prop.I)) +
  geom_histogram(position = "identity", alpha = 0.7, bins = 30,
       colour = "#000000", fill = "#668B8B") +
  labs(x = "Proportion non-native", y = "Count") +
  theme_classic(base_size = 12)

# ggsave(file.path("out", "prop_I_histogram.pdf"), PI_hist, width = 7, height = 5)

mPI.1<-lm(Prop.I~tot.spp,data=city_summary)
summary(mPI.1)

mPI.2<-lm(Prop.I~log(tot.records),data=city_summary)
summary(mPI.2)

mPI.3<-lm(Prop.I~log(gdp),data=city_summary)
summary(mPI.3)

mPI.4<-lm(Prop.I~log(pop),data=city_summary)
summary(mPI.4)

mPI.5<-lm(Prop.I~as.factor(continent),data=city_summary)
summary(mPI.5)
anova(mPI.5)

# Plot relationships
PI_species <- ggplot(city_summary, aes(x = tot.spp, y = Prop.I)) +
  geom_point(colour = "#668B8B", alpha = 0.45, size = 1.4) +
  geom_smooth(method = "lm",formula = y ~ x,se = TRUE,
    level = 0.95,colour = "#17365D",linetype = "dashed") +
  labs(x = "Total number of species", y = "Proportion non-native") +
  theme_classic(base_size = 12)

PI_records <- ggplot(city_summary, aes(x = log(tot.records), y = Prop.I)) +
  geom_point(colour = "#668B8B", alpha = 0.45, size = 1.4, na.rm = TRUE) +
  geom_smooth(method = "lm",formula = y ~ x,se = TRUE,
    level = 0.95,colour = "#17365D",na.rm = TRUE) +
  labs(x = "Log urban records", y = "Proportion non-native") +
  theme_classic(base_size = 12)

PI_gdp <- ggplot(city_summary, aes(x = log(gdp), y = Prop.I)) +
  geom_point(colour = "#668B8B", alpha = 0.45, size = 1.4) +
  geom_smooth(method = "lm",formula = y ~ x,se = TRUE,
    level = 0.95,colour = "#17365D") +
  labs(x = "Log GDP", y = "Proportion non-native") +
  theme_classic(base_size = 12)

PI_population <- ggplot(city_summary, aes(x = log(pop), y = Prop.I)) +
  geom_point(colour = "#668B8B", alpha = 0.45, size = 1.4) +
  geom_smooth(method = "lm",formula = y ~ x,se = TRUE,
    level = 0.95,colour = "#17365D") +
  labs(x = "Log city population", y = "Proportion non-native") +
  theme_classic(base_size = 12)

PI_continent <- ggplot(city_summary, aes(x = continent, y = Prop.I)) +
  geom_boxplot(fill = "#668B8B") +
  scale_x_discrete(guide = guide_axis(angle = 45)) +
  labs(x = "Continent", y = "Proportion non-native") +
  theme_classic(base_size = 12)

# Combine after editing the individual panels.
PI_bivariate <- (PI_hist / PI_species / PI_records |
  PI_gdp / PI_population / PI_continent)+
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 16),
    plot.tag.position = c(0.02, 1.0))

# ggsave("out/prop_I_bivariate.pdf", PI_bivariate, width = 10, height = 12)


#just histogram and continent
PI2<-(PI_hist /  PI_continent)+
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 16),
    plot.tag.position = c(0, 1.0))
# ggsave("out/prop_I_2plot.pdf", PI2, width = 8, height = 7)
