#install the required libraries
library(readxl);library(dplyr);library(ggplot2);library(ggforce);library(latticeExtra)
library(egg);library(spaMM);library(ggrepel);library(rmarkdown);library(rcompanion)
library(BSDA);library(MASS);library(car);library(tidyverse);library(ggpubr);library(rstatix)
library(ggspatial);library(maps);library(ggforce);library(sf);library(rnaturalearth)
library(rnaturalearthdata);library(scales);library(emmeans);library(raster);
library(spaMM);library(ggpubr);library(ggthemes)

#Set up your working drive and get data
setwd("C:/Users/marcu/OneDrive/R_scripts/Technological seasonality")
tech_data <- read_excel("C:/Users/marcu/OneDrive/R_scripts/Technological seasonality/tech_temp_data.xlsx", guess_max = 10000)
tech_data <- read_excel("C:/Users/marcu/OneDrive/R_scripts/Technological seasonality/tech_temp_data.xlsx", guess_max = 10000)

tech_data %>%
  group_by(GRPAT1) %>%
  summarise_all(mean)

tool_fit <-fitme(log(Types)~log(Parts) * GRPAT + Matern(1|Long+Lat), tech_data) #data=subset(trainN, terrestrial=="T")
summary(tool_fit)

lmfit <- lm(data=tech_data, logComplex ~ MAT*GRPAT1)
summary(lmfit)
coef(lmfit)
confint(lmfit)
marg <- emtrends(lmfit, var="logParts")
summary(marg)
pairs(marg)
margtable <- xtable(marg)
print(marg, type = "html")

#stargazer(lmfit,
         # title="Toolkit richness and parts scaling", 
          #digits = 2, align=TRUE, single.row = TRUE, no.space=TRUE, 
          #font.size= "scriptsize", ci=TRUE, ci.level=0.95, 
          #column.sep.width = "5pt", 
          #omit.stat = "adj.rsq",
          #fn="out"
          #column.labels = c("Mammals", "Primates","Mammals", "Primates","Mammals", "Primates"),
          #covariate.labels = c("ln$M$"),
          #dep.var.labels = c("ln[Family, $g_1$]","ln[Band, $g_2$]", "ln[Regional bands, $g_3$]", "ln[Subpopn., $g_4$]", "ln[Metapopn., $g_5$]")
#)

#####################################################################################
#Seasonality plots
Tsig_plot<-ggplot(data = tech_data, mapping = aes(x = MAT, y = Tsig/100)) + #Tsig/100
  geom_point(size = 2, alpha = 0.4, color = 'blue') +
  scale_x_continuous(
    #limits=c(38, 46),
    #sec.axis = sec_axis(trans=~.*-6.88958+292.75752, name="Annual temp. mean, oC")
    ) +
  scale_y_continuous(
    #limits=c(0, NA),
    #sec.axis = sec_axis(trans=~.*5.8854 + 3.8317, name="Annual temp. range, oC")
    ) +
  xlab("Mean annual temperature") +
  ylab("Annual temperature volatility") +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4, color = 'red') + 
  stat_regline_equation(label.y.npc = .1, label.x.npc = .4, aes(label =  paste(..eq.label.., ..rr.label.., 
                                                                                sep = "~~")), size = 3, show.legend = FALSE,) +
  theme_bw() +
  theme(aspect.ratio = 2/3) +
  theme(axis.title = element_text())
Tsig_plot

TR_plot<-ggplot(data = tech_data, mapping = aes(x = MAT, y = TR)) + #Tsig/100
  geom_point(size = 2, alpha = 0.4, color = 'blue') +
  scale_x_continuous(
    #limits=c(38, 46),
    #sec.axis = sec_axis(trans=~.*-6.88958+292.75752, name="Annual temp. mean, oC")
  ) +
  scale_y_continuous(
    #limits=c(0, NA),
    #sec.axis = sec_axis(trans=~.*5.8854 + 3.8317, name="Annual temp. range, oC")
  ) +
  xlab("Mean annual temperature") +
  ylab("Annual temperature range") +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4, color = 'red') + 
  stat_regline_equation(label.y.npc = .1, label.x.npc = .4, aes(label =  paste(..eq.label.., ..rr.label.., 
                                                                               sep = "~~")), size = 3, show.legend = FALSE,) +
  theme_bw() +
  theme(aspect.ratio = 2/3) +
  theme(axis.title = element_text())
TR_plot

TRsig_plot<-ggplot(data = tech_data, mapping = aes(x = TR, y = Tsig/100)) + #Tsig/100
  geom_point(size = 2, alpha = 0.4, color = 'blue') +
  scale_x_continuous(
    #limits=c(38, 46),
    #sec.axis = sec_axis(trans=~.*-6.88958+292.75752, name="Annual temp. mean, oC")
  ) +
  scale_y_continuous(
    #limits=c(0, NA),
    #sec.axis = sec_axis(trans=~.*5.8854 + 3.8317, name="Annual temp. range, oC")
  ) +
  ylab("Annual temperature volatility") +
  xlab("Annual temperature range") +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4, color = 'red') + 
  stat_regline_equation(label.y.npc = .1, label.x.npc = .4, aes(label =  paste(..eq.label.., ..rr.label.., 
                                                                               sep = "~~")), size = 3, show.legend = FALSE,) +
  theme_bw() +
  theme(aspect.ratio = 2/3) +
  theme(axis.title = element_text())
TRsig_plot

ggsave("Tsig_plot.pdf",Tsig_plot, dpi=600)
ggsave("TR_plot.pdf",TR_plot, dpi=600)
ggsave("TRsig_plot.pdf",TRsig_plot, dpi=600)

tempfit <- lm(data=tech_data, Tsig/100 ~ MAT)
summary(tempfit)

corrfit <- cor.test(tech_data$Tsig/100 , tech_data$TR, method = "pearson")
corrfit

#######################################################################

#SpaMM
PT_mm <- fitme(logParts ~ MAT * GRPAT + Matern(1|Long+Lat), data = tech_data, method="REML") #fixed=list(nu=0.5), Random effect = (1|GRPAT1)
summary(PT_mm )
AIC(PT_mm )
confint(PT_mm)

RT_mm <- fitme(logTypes ~ MAT * GRPAT + Matern(1|Long+Lat), data = tech_data, method="REML") #fixed=list(nu=0.5), Random effect = (1|GRPAT1)
summary(RT_mm )
AIC(RT_mm )
confint(RT_mm)

# Marginal and conditional R2 for spaMM spatial Gaussian process models

r2_spaMM <- function(model) {
  
  # Fixed-effect predictions only
  Xbeta <- predict(model, re.form = NA)
  
  # Variance explained by fixed effects
  var_fixed <- var(Xbeta, na.rm = TRUE)
  
  # Extract variance parameters
  rp <- get_ranPars(model)
  
  # Spatial variance
  lambda <- as.numeric(rp$lambda[1])
  
  # Residual variance
  phi <- as.numeric(rp$phi)
  
  # Marginal R2: fixed effects only
  R2_marginal <- var_fixed / (var_fixed + lambda + phi)
  
  # Conditional R2: fixed effects + spatial process
  R2_conditional <- (var_fixed + lambda) / 
    (var_fixed + lambda + phi)
  
  data.frame(
    marginal_R2 = R2_marginal,
    conditional_R2 = R2_conditional,
    var_fixed = var_fixed,
    spatial_variance_lambda = lambda,
    residual_variance_phi = phi
  )
}

# Apply to spatial models
R2_Types <- r2_spaMM(tool_fit)
R2_RT <- r2_spaMM(RT_mm)
R2_PT <- r2_spaMM(PT_mm)
#R2_CT <- r2_spaMM(CT_mm)

# Combine results
R2_table <- rbind(
  cbind(Model = "R(T)~P(T)", R2_Types),
  cbind(Model = "R(T)~T", R2_RT),
  cbind(Model = "P(T)~T", R2_PT)
  #cbind(Model = "C(T): logComplex", R2_CT)
)

R2_table



#CT_mm <- fitme(logComplex ~ MAT * GRPAT + Matern(1|Long+Lat), data = tech_data, method="REML") #fixed=list(nu=0.5),
#summary(CT_mm)
#coef(CT_mm)
#AIC(CT_mm )
#confint(CT_mm)

RT_marg_mm <- emtrends(RT_mm, var="logTypes")
summary(RT_mm)
pairs(RT_mm)


####################################################################################
#bivariate plot
p5 <- types_plot<-ggplot(data = tech_data, mapping = aes(x = MAT, y = log(Types), color=GRPAT1)) + #MinTColdM, MaxTWarmM
  geom_point(size = 2, alpha = 0.6) +
  #ylim(1,5) +
  #scale_y_continuous(trans = "ln", limits = c(NA, NA)) +
  geom_abline(intercept = 3.15, slope = -0.0272, col = "red", lty = "dashed", lwd = 1) +
  geom_abline(intercept = 3.44, slope = -0.0184, col = "blue", lty = "dashed", lwd = 1) +
  geom_abline(intercept = 3.79, slope = -0.0026, col = "green", lty = "dashed", lwd = 1) +
  labs(
    x = "Mean annual temp", #Min T, MaxT
    y = "ln[Tool richess]") +
  #ylim(NA,5) +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4) + 
  stat_regline_equation(label.y.npc = .2, label.x.npc = .2, aes(label =  paste(..eq.label.., ..rr.label.., 
    sep = "~~")), size = 3, show.legend = FALSE,) +
  guides(color=none) +
  theme_bw() +
  theme(legend.title = element_blank(),
        text = element_text(size = 12),
        legend.text = element_text(size = 9)) +
  guides(color="none") +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.9, 0.9)  # Top right corner
  ) +
  theme(aspect.ratio = 2/3)
types_plot

types_plot2<-ggExtra::ggMarginal(
  p = p5,
  type = 'density',
  margins = 'y',
  size = 5,
  groupColour = TRUE,
  fill = 'gray'
)


p6 <- parts_plot<-ggplot(data = tech_data, mapping = aes(x = MAT, y = log(Parts), color=GRPAT1)) + 
  geom_point(size = 2, alpha = 0.6) +
  #ylim(1,6) +
  #scale_y_log10(limits = c(NA, NA)) +
  geom_abline(intercept = 4.40, slope = -0.039, col = "red", lty = "dashed", lwd = 1) +
  geom_abline(intercept = 5.00, slope = -0.036, col = "blue", lty = "dashed", lwd = 1) +
  geom_abline(intercept = 4.99, slope = -0.004, col = "green", lty = "dashed", lwd = 1) +
  labs(
    x = "Mean annual temperature",
    y = "ln[Tool parts]") +
  #ylim(NA,7) +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4) + 
  stat_regline_equation(label.y.npc = .2, label.x.npc = .1, aes(label =  paste(..eq.label.., ..rr.label.., 
                                                                                  sep = "~~")), size = 3, show.legend = FALSE,) +
  guides(color="none") +
  theme_bw() +
  #theme(legend.title = element_blank(),
        #legend.position = c(0.75,0.22),
        #text = element_text(size = 12),
        #legend.text = element_text(size = 9),
        #legend.position="bottom") +
  #guides(color=guide_legend(override.aes=list(fill=NA))) +
  theme(aspect.ratio = 2/3)
parts_plot

parts_plot2<-ggExtra::ggMarginal(
  p = p6,
  type = 'density',
  margins = 'y',
  size = 5,
  groupColour = TRUE,
  fill = 'gray'
)

p7 <- complex_plot<-ggplot(data = tech_data, mapping = aes(x = MAT, y = log(Complex), color=GRPAT1)) + 
  geom_point(size = 2, alpha = 0.6) +
  #ylim(0,2) +
  #scale_y_log10(limits = c(NA, NA)) +
  geom_abline(intercept = 1.2269, slope = -0.0055, col = "red", lty = "dashed", lwd = 1) +
  geom_abline(intercept = 1.3732, slope = -0.0152, col = "blue", lty = "dashed", lwd = 1) +
  geom_abline(intercept = 1.1571, slope = -0.0000, col = "green", lty = "dashed", lwd = 1) +
  labs(
    x = "Mean annual temperature",
    y = "ln[Tool complexity]") +
  #ylim(0,2.25) +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4) + 
  stat_regline_equation(label.y.npc = .2, label.x.npc = .1, aes(label =  paste(..eq.label.., ..rr.label.., 
                                                                                  sep = "~~")), size = 3, show.legend = FALSE,) +
  guides(color="none") +
  theme_bw() +
  theme(legend.title = element_blank(),
        #legend.position = c(0.75,0.22),
        text = element_text(size = 12)) +
        #legend.text = element_text(size = 9)) +
  #guides(color=guide_legend(override.aes=list(fill=NA))) +
  theme(aspect.ratio = 2/3)
complex_plot

complex_plot2<-ggExtra::ggMarginal(
  p = p7,
  type = 'density',
  margins = 'y',
  size = 5,
  groupColour = TRUE,
  fill = 'gray'
)

tool_plots <- egg::ggarrange(types_plot, parts_plot, complex_plot, #Eplot,
                             labels = c("A", "B", "C"), #, "D"
                             label.args = list(gp = grid::gpar(font = 2, cex = 1.5)),
                             #widths = c(5,5),
                             #heights = c(3,1),
                             ncol = 1, nrow = 3)
tool_plots

ggsave("types_plot.pdf",types_plot, dpi=600)
ggsave("parts_plot.pdf",parts_plot, dpi=600)
#ggsave("complex_plot.pdf",complex_plot, dpi=600)
ggsave("types_plot2.pdf",types_plot2, dpi=600)
ggsave("parts_plot2.pdf",parts_plot2, dpi=600)
#ggsave("complex_plot2.pdf",complex_plot2, dpi=600)

###################################################################################
#scaling plot
p8 <- tp_scaling<-ggplot(data = tech_data, mapping = aes(y = Types, x = Parts, color=GRPAT1)) + 
  geom_point(size = 2, alpha = 0.6) +
  labs(
    y = "ln[Toolkit richness]",
    x = "ln[Toolkit parts]") +
  scale_x_log10(limits = c(NA, NA)) +
  scale_y_log10(limits = c(NA, NA)) +
  #xlim(0,NA) +
  #ylim(0,NA) +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4) + 
  stat_regline_equation(label.y.npc = .999, label.x.npc = .01, aes(label =  paste(..eq.label.., ..rr.label.., 
                                                                                  sep = "~~")), size = 3, show.legend = FALSE,) +
  guides(color="none") +
  theme_bw() +
  theme(
    axis.text=element_text(size=12),
    axis.title.x = element_text(size=14),
    axis.title.y = element_text(size=14)) + 
  theme(legend.key = element_rect(fill = "white")) +
  theme(legend.title = element_blank())+ 
  scale_color_discrete(labels = c("Mobile foragers", "Subsistence farmers", "Sedentary foragers"))+
  #theme(legend.title = element_blank(),
        #legend.position = c(0.75,0.25),
       # text = element_text(size = 9)) +
  #guides(color=guide_legend(override.aes=list(fill=NA))) +
  theme(aspect.ratio = 2/3)
#tp_scaling

marg_scaling<-ggExtra::ggMarginal(
  p = p8,
  type = 'density',
  margins = 'both',
  size = 5,
  groupColour = TRUE,
  fill = 'gray'
)

ggsave("scaling.jpg",tp_scaling, dpi=600)
ggsave("marg_scaling.pdf",marg_scaling, dpi=600)

#Tool complexity
xm<-ggplot(data = tech_data, mapping = aes(x = Tsig/100, y = logComplex, color=GRPAT1)) + 
  geom_point(size = 1, alpha = 0.6) +
  labs(
    x = "Temperature seasonality",
    y = "log[Tool complexity]") +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4) + 
  stat_regline_equation(label.y.npc = .25, label.x.npc = .45, aes(label =  paste(..eq.label.., ..rr.label.., 
                                                                                sep = "~~")), size = 2, show.legend = FALSE,) +
  theme_bw() +
  theme(legend.title = element_blank(),
        #legend.position = c(0.75,0.22),
        text = element_text(size = 12),
        legend.text = element_text(size = 9),
        legend.position="bottom") +
  guides(color=guide_legend(override.aes=list(fill=NA))) +
  theme(aspect.ratio = 2/3)

xs<-ggplot(data = tech_data, mapping = aes(x = TR, y = logComplex, color=GRPAT1)) + 
  geom_point(size = 1, alpha = 0.6) +
  labs(
    x = "Precipitation seasonality",
    y = "log[Tool complexity]") +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4) + 
  stat_regline_equation(label.y.npc = .25, label.x.npc = .5, aes(label =  paste(..eq.label.., ..rr.label.., 
                                                                                sep = "~~")), size = 2, show.legend = FALSE,) +
  guides(color=FALSE) +
  theme_bw() +
  theme(legend.title = element_blank(),
        #legend.position = c(0.75,0.22),
        text = element_text(size = 12)) +
  #legend.text = element_text(size = 9)) +
  #guides(color=guide_legend(override.aes=list(fill=NA))) +
  theme(aspect.ratio = 2/3)

toolcomplex_plots <- egg::ggarrange(xm, xs, 
                             labels = c("A", "B"),
                             label.args = list(gp = grid::gpar(font = 2, cex = 1.5)),
                             ncol = 2, nrow = 1)
toolcomplex_plots

ggsave("toolcomplex_plots.pdf",toolcomplex_plots, dpi=600)

#Pop size plots
pn<-ggplot(data = tech_data, mapping = aes(x = logN, y = logParts, color=GRPAT1)) + 
  geom_point(size = 1, alpha = 0.6) +
  labs(
    x = "log[Population size]",
    y = "log[Tool parts]") +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4) + 
  stat_regline_equation(label.y.npc = .3, label.x.npc = .5, aes(label =  paste(..eq.label.., ..rr.label.., 
                                                                                sep = "~~")), size = 3, show.legend = FALSE,) +
  guides(color=FALSE) +
  theme_bw() +
  theme(legend.title = element_blank(),
        legend.position = c(0.22,0.22),
        text = element_text(size = 12),
        legend.text = element_text(size = 9)) +
  guides(color=FALSE) +
  theme(aspect.ratio = 2/3)

tn<-ggplot(data = tech_data, mapping = aes(x = logN, y = logTypes, color=GRPAT1)) + 
  geom_point(size = 1, alpha = 0.6) +
  labs(
    x = "log[Population size]",
    y = "log[Tool types]") +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4) + 
  stat_regline_equation(label.y.npc = .3, label.x.npc = .5, aes(label =  paste(..eq.label.., ..rr.label.., 
                                                                                sep = "~~")), size = 3, show.legend = FALSE,) +
  theme_bw() +
  theme(legend.title = element_blank(),
        #legend.position = c(0.75,0.22),
        text = element_text(size = 12),
        legend.text = element_text(size = 9)) +
        #legend.position="bottom") +
  #guides(color=guide_legend(override.aes=list(fill=NA))) +
  guides(color=FALSE) +
  theme(aspect.ratio = 2/3)
tn

cn<-ggplot(data = tech_data, mapping = aes(x = logN, y = logComplex, color=GRPAT1)) + 
  geom_point(size = 1, alpha = 0.6) +
  labs(
    x = "log[Population size]",
    y = "log[Tool complexity]") +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4) + 
  stat_regline_equation(label.y.npc = .3, label.x.npc = .5, aes(label =  paste(..eq.label.., ..rr.label.., 
                                                                                sep = "~~")), size = 3, show.legend = FALSE,) +
  guides(color=FALSE) +
  theme_bw() +
  theme(legend.title = element_blank(),
        #legend.position = c(0.75,0.22),
        text = element_text(size = 12),
        legend.text = element_text(size = 9))+
        #legend.position="bottom") +
  #guides(color=guide_legend(override.aes=list(fill=NA))) +
  theme(aspect.ratio = 2/3)
cn

n_plots <- ggarrange(tn, pn, cn,
                             labels = c("A", "B", "C"),
                             ncol = 2, nrow = 2)
n_plots

ggsave("n_plots.pdf",n_plots, dpi=600)

#Pop size by seasonality
n1<-ggplot(data = tech_data, mapping = aes(x = Tsig/100, y = logN, color=GRPAT1)) + 
  geom_point(size = 1, alpha = 0.6) +
  labs(
    x = "Temperature seasonality",
    y = "log[Population size]") +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4) + 
  stat_regline_equation(label.y.npc = .95, label.x.npc = .6, aes(label =  paste(..eq.label.., ..rr.label.., 
                                                                               sep = "~~")), size = 3, show.legend = FALSE,) +
  theme_bw() +
  theme(legend.title = element_blank(),
        #legend.position = c(0.75,0.22),
        text = element_text(size = 12),
        legend.text = element_text(size = 9)) +
  #legend.position="bottom") +
  #guides(color=guide_legend(override.aes=list(fill=NA))) +
  guides(color=FALSE) +
  theme(aspect.ratio = 2/3)

n2<-ggplot(data = tech_data, mapping = aes(x = Pcv, y = logN, color=GRPAT1)) + 
  geom_point(size = 1, alpha = 0.6) +
  labs(
    x = "Precipitation seasonality",
    y = "log[Population size]") +
  geom_smooth(method = lm, fill = "light grey", alpha = 0.4) + 
  stat_regline_equation(label.y.npc = .3, label.x.npc = .6, aes(label =  paste(..eq.label.., ..rr.label.., 
                                                                               sep = "~~")), size = 3, show.legend = FALSE,) +
  guides(color=FALSE) +
  theme_bw() +
  theme(legend.title = element_blank(),
        #legend.position = c(0.75,0.22),
        text = element_text(size = 12),
        legend.text = element_text(size = 9))+
  #legend.position="bottom") +
  #guides(color=guide_legend(override.aes=list(fill=NA))) +
  theme(aspect.ratio = 2/3)

nx_plots <- egg::ggarrange(n1, n2,
                     labels = c("A", "B"),
                     label.args = list(gp = grid::gpar(font = 2, cex = 1.5)),
                     ncol = 2, nrow = 1)
nx_plots

ggsave("nx_plots.pdf",nx_plots, dpi=600)


#violin plots
my_comparisons_parts <- list( c("Egalitarian HG", "Farmer"),c("Farmer", "Ranked HG"), c("Egalitarian HG", "Ranked HG"))
freq_parts<-ggplot(tech_data, aes(GRPAT1, Parts, fill=GRPAT1)) + 
  geom_jitter(position=position_jitter(0.1), alpha = 0.8, aes(color = GRPAT1)) +
  geom_violin(alpha = 0.3) +
  geom_boxplot(color = "white", width = 0.1, alpha = 0.3, outlier.shape = NA) +
  guides(color = FALSE) +
  guides(fill = FALSE) +
  labs(
    y = "Number of tool parts") +
  #scale_y_log10(breaks = trans_breaks("log10", function(x) 10^x),
  #labels = trans_format("log10", math_format(10^.x))) +
  #scale_y_continuous(trans = log10_trans(), labels = number) +
  #scale_x_continuous(trans = log10_trans()) +
  ylim(1, 850) +
  theme_bw() +
  stat_compare_means(comparisons = my_comparisons_parts)+ # Add pairwise comparisons p-value, , label.y = c(7, 8, 9)
  theme(axis.title.x = element_blank(),
        text = element_text(size = 12)) +
  theme(aspect.ratio = 2/3)

my_comparisons_types <- list( c("Egalitarian HG", "Farmer"), c("Farmer", "Ranked HG"), c("Egalitarian HG", "Ranked HG"))
freq_types<-ggplot(tech_data, aes(GRPAT1, Types, fill=GRPAT1)) + 
  geom_jitter(position=position_jitter(0.1), alpha = 0.8, aes(color = GRPAT1)) +
  geom_violin(alpha = 0.3) +
  geom_boxplot(color = "white", width = 0.1, alpha = 0.3, outlier.shape = NA) +
  guides(color = FALSE) +
  guides(fill = FALSE) +
  labs(
    y = "Number of tool types") +
  #scale_y_log10(breaks = trans_breaks("log10", function(x) 10^x),
  #labels = trans_format("log10", math_format(10^.x))) +
  #scale_y_continuous(trans = log10_trans(), labels = number) +
  #scale_x_continuous(trans = log10_trans()) +
  ylim(0, 160) +
  theme_bw() +
  stat_compare_means(comparisons = my_comparisons_types)+ # Add pairwise comparisons p-value, label.y = c(7, 8, 9)
  theme(axis.title.x = element_blank(),
        text = element_text(size = 12)) +
  theme(aspect.ratio = 2/3)

my_comparisons_comp <- list( c("Egalitarian HG", "Farmer"), c("Farmer", "Ranked HG"), c("Egalitarian HG", "Ranked HG"))
freq_comp<-ggplot(tech_data, aes(GRPAT1, Complex, fill=GRPAT1)) + 
  geom_jitter(position=position_jitter(0.1), alpha = 0.8, aes(color = GRPAT1)) +
  geom_violin(alpha = 0.3) +
  geom_boxplot(color = "white", width = 0.1, alpha = 0.3, outlier.shape = NA) +
  guides(color = FALSE) +
  guides(fill = FALSE) +
  labs(
    y = "Tool complexity") +
  #scale_y_log10(breaks = trans_breaks("log10", function(x) 10^x),
  #labels = trans_format("log10", math_format(10^.x))) +
  #scale_y_continuous(trans = log10_trans(), labels = number) +
  #scale_x_continuous(trans = log10_trans()) +
  ylim(1, 8.5) +
  theme_bw() +
  stat_compare_means(comparisons = my_comparisons_comp)+ # Add pairwise comparisons p-value, label.y = c(7, 8, 9)
  #stat_compare_means(method = "t.test", label.y = 10) +    
  theme(axis.title.x = element_blank(),
        text = element_text(size = 12)) +
  theme(aspect.ratio = 2/3)

my_comparisons_n <- list( c("Egalitarian HG", "Farmer"), c("Farmer", "Ranked HG"), c("Egalitarian HG", "Ranked HG"))
freq_n<-ggplot(tech_data, aes(GRPAT1, logN, fill=GRPAT1)) + 
  geom_jitter(position=position_jitter(0.1), alpha = 0.8, aes(color = GRPAT1)) +
  geom_violin(alpha = 0.3) +
  geom_boxplot(color = "white", width = 0.1, alpha = 0.3, outlier.shape = NA) +
  guides(color = FALSE) +
  guides(fill = FALSE) +
  labs(
    y = "log[Population size]") +
  #scale_y_log10(breaks = trans_breaks("log10", function(x) 10^x),
  #labels = trans_format("log10", math_format(10^.x))) +
  #scale_y_continuous(trans = log10_trans(), labels = number) +
  #scale_x_continuous(trans = log10_trans()) +
  ylim(NA, 23) +
  theme_bw() +
  stat_compare_means(comparisons = my_comparisons_n)+ # Add pairwise comparisons p-value, label.y = c(7, 8, 9)
  #stat_compare_means(method = "t.test", label.y = 10) +    
  theme(axis.title.x = element_blank(),
        text = element_text(size = 12)) +
  theme(aspect.ratio = 2/3)

freqs <- egg::ggarrange(freq_types, freq_parts, freq_comp, freq_n,
                             labels = c("A", "B", "C", "D"),
                             label.args = list(gp = grid::gpar(font = 2, cex = 1.5)),
                             ncol = 2, nrow = 2)
freqs

ggsave("freqs.pdf",freqs, dpi=600)

anova <- lm(Complex~GRPAT1, tech_data)
summary(anova)
table <-aov(anova)
table
TUKEY <- TukeyHSD(x=table, conf.level=0.95)
TUKEY

#Plot linear distributions
#my_comparisons_n <- list( c("Egalitarian HG", "Farmer"), c("Farmer", "Ranked HG"), c("Egalitarian HG", "Ranked HG"))
types<-ggplot(tech_data, aes(Types, fill = GRPAT1)) + 
  geom_density(alpha = 0.5) +
  guides(color = "none") +
  guides(fill = "none") +
  labs(
    y = "Probability",
    x = "Tool types") +
  #scale_y_log10(breaks = trans_breaks("log10", function(x) 10^x),
  #labels = trans_format("log10", math_format(10^.x))) +
  #scale_y_continuous(trans = log10_trans(), labels = number) +
  #scale_x_continuous(trans = log10_trans()) +
  ylim(0, NA) +
  xlim(0,150) +
  theme_bw() +
  #stat_compare_means(comparisons = my_comparisons_n)+ # Add pairwise comparisons p-value, label.y = c(7, 8, 9)
  #stat_compare_means(method = "t.test", label.y = 10) +    
  #theme(axis.title.x = element_blank(),
        #text = element_text(size = 12)) +
  theme(aspect.ratio = 2/3)

parts<-ggplot(tech_data, aes(Parts, fill = GRPAT1)) + 
  geom_density(alpha = 0.5) +
  guides(color = "none") +
  guides(fill = "none") +
  labs(
    y = "Probability",
    x = "Tool components") +
  #scale_y_log10(breaks = trans_breaks("log10", function(x) 10^x),
  #labels = trans_format("log10", math_format(10^.x))) +
  #scale_y_continuous(trans = log10_trans(), labels = number) +
  #scale_x_continuous(trans = log10_trans()) +
  ylim(0, NA) +
  xlim(0,700) +
  theme_bw() +
  #stat_compare_means(comparisons = my_comparisons_n)+ # Add pairwise comparisons p-value, label.y = c(7, 8, 9)
  #stat_compare_means(method = "t.test", label.y = 10) +    
  #theme(axis.title.x = element_blank(),
  #text = element_text(size = 12)) +
  theme(aspect.ratio = 2/3)

comp<-ggplot(tech_data, aes(Parts/Types, fill = GRPAT1)) + 
  geom_density(alpha = 0.5) +
  guides(color = "none") +
  guides(fill = "none") +
  labs(
    y = "Probability",
    x = "Tool complexity") +
  #scale_y_log10(breaks = trans_breaks("log10", function(x) 10^x),
  #labels = trans_format("log10", math_format(10^.x))) +
  #scale_y_continuous(trans = log10_trans(), labels = number) +
  #scale_x_continuous(trans = log10_trans()) +
  ylim(0, NA) +
  xlim(0,8) +
  theme_bw() +
  #stat_compare_means(comparisons = my_comparisons_n)+ # Add pairwise comparisons p-value, label.y = c(7, 8, 9)
  #stat_compare_means(method = "t.test", label.y = 10) +    
  #theme(axis.title.x = element_blank(),
  #text = element_text(size = 12)) +
  theme(aspect.ratio = 2/3)

linear_dists <- egg::ggarrange(types, parts, comp,
                        labels = c("A", "B", "C"),
                        label.args = list(gp = grid::gpar(font = 2, cex = 1.5)),
                        ncol = 3, nrow = 1)
linear_dists

ggsave("linear_dists.pdf",linear_dists, dpi=600)

# Generate world map
world <- ne_countries(scale = "medium", returnclass = "sf")
class(world)

toolmap <- ggplot() +
  geom_sf(data = world, alpha = 1, fill = "gray70", colour = "gray70", size = 0.1) +
  coord_sf(ylim = c(-58,85), clip = "on", label_axes = list(bottom = "E", left = "N"), expand = FALSE) +
  geom_point(data=tech_data, aes(x = Long, y = Lat, color = GRPAT1), size = 2, alpha = 0.8) + #, show.legend=FALSE
  #geom_text_repel(data=tech_data, aes(x = Long, y = Lat, label=Groups2), nudge_y = 1, nudge_x = 1, size = 3, force = 2, max.overlaps = Inf) +
  xlab("Longitude") +
  ylab("Latitude") +
  #scale_color_manual(values = c("Black", "Red", "Green", "Yellow", "Blue")) +
  #guides(size = FALSE) +
  guides(color = FALSE) +
  #scale_size(range = c(1,8)) +
  #annotation_scale(location = "bl", width_hint = 0.25, unit_category = "metric") +
  #annotation_north_arrow(location = "bl", which_north = "true", pad_x = unit(0.1, "in"), pad_y = unit(0.25, "in"),
  #style = north_arrow_fancy_orienteering) +
  theme_bw() +
  theme(panel.grid.major = element_line(color = gray(0.5), linetype = "dashed", size = 0.5),
        panel.background = element_rect(fill = "aliceblue", color = "white"),
        #panel.grid.major = element_line(colour = "black"),
        #panel.grid.major = element_blank(),
        plot.background = element_rect(fill = "white"))
toolmap
ggsave("toolmap.pdf", toolmap, height = 7, width = 9, dpi = 600)

#worldclim data
clim1<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_1.tif"))
clim2<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_2.tif"))
clim3<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_3.tif"))
clim4<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_4.tif"))
clim5<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_5.tif"))
clim6<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_6.tif"))
clim7<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_7.tif"))
clim8<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_8.tif"))
clim9<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_9.tif"))
clim10<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_10.tif"))
clim11<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_11.tif"))
clim12<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_12.tif"))
clim13<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_13.tif"))
clim14<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_14.tif"))
clim15<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_15.tif"))
clim16<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_16.tif"))
clim17<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_17.tif"))
clim18<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_18.tif"))
clim19<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/Worldclim/wc2.1_10m_bio_19.tif"))

plot(clim9, main="Annual Mean Temperature", xlab="Longitude",ylab="Latitude",cex.axis=1.3, cex.lab=1.4, cex.main=1.5,col=rev(heat.colors(10)))


coords<-data.frame(Long=tech_data$Long, Lat=tech_data$Lat)
sppoints <- SpatialPoints(coords, proj4string=CRS('+proj=longlat +datum=WGS84'))
tp <- spTransform(sppoints, crs(clim1))

bio1<-extract(clim1, tp)
bio2<-extract(clim2, tp)
bio3<-extract(clim3, tp)
bio4<-extract(clim4, tp)
bio5<-extract(clim5, tp)
bio6<-extract(clim6, tp)
bio7<-extract(clim7, tp)
bio8<-extract(clim8, tp)
bio9<-extract(clim9, tp)
bio10<-extract(clim10, tp)
bio11<-extract(clim11, tp)
bio12<-extract(clim12, tp)
bio13<-extract(clim13, tp)
bio14<-extract(clim14, tp)
bio15<-extract(clim15, tp)
bio16<-extract(clim16, tp)
bio17<-extract(clim17, tp)
bio18<-extract(clim18, tp)
bio19<-extract(clim19, tp)

bioclimdata_tools <- data.frame(Column1 = tech_data$Lat,
                 Column2 = tech_data$Long,
                 Column3 =bio1,
                 Column4 =bio2,
                 Column5 =bio3,
                 Column6 =bio4,
                 Column7 =bio5,
                 Column8 =bio6,
                 Column9 =bio7,
                 Column10 =bio8,
                 Column11 =bio9,
                 Column12 =bio10,
                 Column13 =bio11,
                 Column14 =bio12,
                 Column15 =bio13,
                 Column16 =bio14,
                 Column17 =bio15,
                 Column18 =bio16,
                 Column19 =bio17,
                 Column20 =bio18,
                 Column21 =bio19,
                 column22 = tech_data$Groups)
print (bioclimdata_tools)
write.csv(bioclimdata_tools,"bioclimdata_tools.csv", row.names = FALSE)

#NPP data
npp1<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/NPP_data/NPP_jan.h5"))
npp2<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/NPP_data/NPP_feb.h5"))
npp3<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/NPP_data/NPP_mar.h5"))
npp4<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/NPP_data/NPP_apr.h5"))
npp5<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/NPP_data/NPP_may.h5"))
npp6<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/NPP_data/NPP_jun.h5"))
npp7<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/NPP_data/NPP_jul.h5"))
npp8<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/NPP_data/NPP_aug.h5"))
npp9<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/NPP_data/NPP_sep.h5"))
npp10<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/NPP_data/NPP_oct.h5"))
npp11<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/NPP_data/NPP_nov.h5"))
npp12<-raster(choose.files("C:/Users/dja606/OneDrive/R_scripts/Changizi/NPP_data/NPP_dec.h5"))

plot(clim9, main="Annual Mean Temperature", xlab="Longitude",ylab="Latitude",cex.axis=1.3, cex.lab=1.4, cex.main=1.5,col=rev(heat.colors(10)))


coords<-data.frame(Long=tech_data$Long, Lat=tech_data$Lat)
sppoints <- SpatialPoints(coords, proj4string=CRS('+proj=longlat +datum=WGS84'))
tp <- spTransform(sppoints, crs(clim1))

bio1<-extract(clim1, tp)
bio2<-extract(clim2, tp)
bio3<-extract(clim3, tp)
bio4<-extract(clim4, tp)
bio5<-extract(clim5, tp)
bio6<-extract(clim6, tp)
bio7<-extract(clim7, tp)
bio8<-extract(clim8, tp)
bio9<-extract(clim9, tp)
bio10<-extract(clim10, tp)
bio11<-extract(clim11, tp)
bio12<-extract(clim12, tp)
bio13<-extract(clim13, tp)
bio14<-extract(clim14, tp)
bio15<-extract(clim15, tp)
bio16<-extract(clim16, tp)
bio17<-extract(clim17, tp)
bio18<-extract(clim18, tp)
bio19<-extract(clim19, tp)

bioclimdata_tools <- data.frame(Column1 = tech_data$Lat,
                                Column2 = tech_data$Long,
                                Column3 =bio1,
                                Column4 =bio2,
                                Column5 =bio3,
                                Column6 =bio4,
                                Column7 =bio5,
                                Column8 =bio6,
                                Column9 =bio7,
                                Column10 =bio8,
                                Column11 =bio9,
                                Column12 =bio10,
                                Column13 =bio11,
                                Column14 =bio12,
                                Column15 =bio13,
                                Column16 =bio14,
                                Column17 =bio15,
                                Column18 =bio16,
                                Column19 =bio17,
                                Column20 =bio18,
                                Column21 =bio19,
                                column22 = tech_data$Groups)
print (bioclimdata_tools)
write.csv(bioclimdata_tools,"bioclimdata_tools.csv", row.names = FALSE)

library(geodata)
MAPPP<-worldclim_global('tavg', res=10 ,path='YOUR WORKING PATH HERE')
# if you dont want to download the whole world, use worldclim_tile() or worldclim_country()
southA<-crop(MAPPP,extent(-82,-34,-60,15))
# To focus on south America
plot(southA)
