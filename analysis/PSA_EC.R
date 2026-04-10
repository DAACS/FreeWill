library(psa) # remotes::install_github('jbryer/psa')

load('../data/daacs-ec.rda')
ec.ps.formu <- TreatCCS100 ~ Age + MilitaryStudent + ENGLISH_LANGUAGE_NATIVE +
	EMPLOYMENT_STATUS + First_Generation + GENDER +
	ETHNICITY + INCOME_RANGE_CODE + DIVISION_CODE +
	Initial_TRANSFER_CREDITS_EARNED

daacs.ec$TreatCCS100 <- daacs.ec$TreatLevels %in% c('Assessment Only', 'Feedback', 'Control-CCS100')
daacs.ec$TreatDAACS <- daacs.ec$TreatLevels %in% c('Feedback')
table(daacs.ec$TreatLevels, daacs.ec$TreatCCS100, useNA = 'ifany')
# table(daacs.ec$TreatCCS100, useNA = 'ifany')
lr_out <- glm(ec.ps.formu, data = daacs.ec, family = binomial(link = 'logit'))
# summary(lr_out)
# table(daacs.ec$TreatLevels, useNA = 'ifany')

daacs.ec.treat <- daacs.ec[daacs.ec$Treat,]
daacs.ec.control <- daacs.ec[!daacs.ec$Treat,]

lr_out_treat <- glm(ec.ps.formu, data = daacs.ec.treat, family = binomial(link='logit'))
lr_out_control <- glm(ec.ps.formu, data = daacs.ec.control, family = binomial(link = 'logit'))
# control_predict <- predict(lr_out_treat, newdata = daacs.ec.control, type = 'response')


p_treat <- psa::loess_plot(
	ps = fitted(lr_out_treat, type = 'response'),
	outcome = as.integer(daacs.ec.treat$SuccessTerm1),
	treatment = daacs.ec.treat$TreatCCS100
	# plot.strata = 5
)

p_control <- psa::loess_plot(
	ps = fitted(lr_out_control, type = 'response'),
	outcome = as.integer(daacs.ec.control$SuccessTerm1),
	treatment = daacs.ec.control$TreatCCS100
)


# Dosage analysis
daacs.ec.treat2 <- daacs.ec.treat |> filter(TreatLevels %in% c('Assessment Only', 'Feedback'))
daacs.ec.control2 <- daacs.ec.control |> filter(TreatLevels %in% c('Control-CCS100'))


lr_dosage <- glm(update.formula(ec.ps.formu, TreatDAACS ~ .),
				 data = daacs.ec.treat2,
				 family = binomial(link = 'logit'))

summary(lr_dosage)

daacs.ec.treat2$ps <- predict(lr_dosage, type = 'response')
daacs.ec.control2$ps <- predict(lr_dosage, newdata = daacs.ec.control2, type = 'response')

ec.combined <- rbind(daacs.ec.treat, daacs.ec.control)
ec.combined$ps <- predict(lr_dosage, newdata = ec.combined, type = 'response')

ec.combined2 <- rbind(daacs.ec.treat2, daacs.ec.control2)


breaks <- psa::get_strata_breaks(ps = ec.combined2$ps, n_strata = 5)
ec.combined2$strata <- cut(ec.combined2$ps,
						  breaks = breaks$breaks,
						  include.lowest = TRUE,
						  labels = breaks$labels$strata)

table(ec.combined2$TreatLevels, ec.combined2$TreatDAACS)
rows <- ec.combined2$TreatLevels %in% c('Feedback', 'Assessment Only')
PSAgraphics::circ.psa(
	strata = ec.combined2[rows,]$strata,
	treatment = ec.combined2[rows,]$TreatDAACS,
	response = as.integer(ec.combined2[rows,]$SuccessTerm1),
	xlab = 'Assessment Only',
	ylab = 'Feedback',
	main = 'DAACS Feedback versus Assessment Only'
)

# ec.combined$ENGLISH_LANGUAGE_NATIVE <- as.logical(ec.combined$ENGLISH_LANGUAGE_NATIVE)
# ec.combined$First_Generation <- as.logical(ec.combined$First_Generation)

all.vars(ec.ps.formu)[-1]
str(ec.combined2[,all.vars(ec.ps.formu)[-1]])

for(i in all.vars(ec.ps.formu)[-1]) {
	if(is.numeric(ec.combined2[,i])) {
		PSAgraphics::box.psa(ec.combined2[rows,i],
							 strata = ec.combined2[rows,]$strata,
							 treatment = ec.combined2[rows,]$TreatDAACS,
							 main = i)
	} else {
		PSAgraphics::cat.psa(ec.combined2[rows,i],
							 strata = ec.combined2[rows,]$strata,
							 treatment = ec.combined2[rows,]$TreatDAACS,
							 main = i)
	}
}




rows <- ec.combined2$TreatLevels %in% c('Feedback', 'Control-CCS100')
PSAgraphics::circ.psa(
	strata = ec.combined2[rows,]$strata,
	treatment = ec.combined2[rows,]$TreatDAACS,
	response = as.integer(ec.combined2[rows,]$SuccessTerm1),
	xlab = 'Control',
	ylab = 'Feedback',
	main = 'DAACS Feedback versus Control'
)



# x_limits <- c(0.15, .4) # Trimming the range since there are too few observations on the ends
x_limits <- c(.3, .65)

p_density <- ec.combined |> ggplot(aes(x = ps, color = TreatLevels)) +
	geom_density() +
	xlim(x_limits) +
	scale_color_brewer(type = 'qual', palette = 2) +
	theme(legend.position = 'none') +
	xlab('')
p_density

p_loess <- ec.combined |>
	ggplot(aes(x = ps, y = as.integer(SuccessTerm1), group = TreatLevels, color = TreatLevels)) +
	# geom_point(alpha = 0.1) +
	# geom_rug(alpha = 0.1) +
	scale_color_brewer(type = 'qual', palette = 2) +
	xlab('Propensity Score') + ylab('Success Term 1') +
	xlim(x_limits) +
	ylim(c(0, 1)) +
	geom_smooth(formula = y ~ x, method = 'loess', se = FALSE) +
	theme(legend.position = 'bottom')
p_loess

cowplot::plot_grid(p_density, p_loess, ncol = 1, align = 'v', rel_heights = c(1,3))




aligned <- cowplot::align_plots(p_density, p_loess, align = 'v')
cowplot::ggdraw(aligned[[1]])
plot(aligned)

# psa_tmp <- rbind(daacs.ec.treat, daacs.ec.control)
ec_daacs_treat <- daacs.ec.treat |>
	filter(TreatLevels %in% c('Feedback', 'Assessment Only')) |>
	mutate(TreatDAACS = TreatLevels == 'Feedback')
lr_daacs_treat <- glm(update.formula(ec.ps.formu, TreatDAACS ~ .),
					  data = ec_daacs_treat,
					  family = binomial(link = 'logit'))

ec_daacs_treat$ps <- fitted(lr_daacs_treat, type = 'response')
breaks5 <- psa::get_strata_breaks(ec_daacs_treat$ps)
ec_daacs_treat$strata <- cut(x = ec_daacs_treat$ps,
							 breaks = breaks5$breaks,
							 include.lowest = TRUE,
							 labels = breaks5$labels$strata)




stratification_plot(
	ps = ec_daacs_treat$ps,
	treatment = ec_daacs_treat$TreatDAACS,
	outcome = as.integer(ec_daacs_treat$SuccessTerm1)
)

PSAgraphics::circ.psa(
	strata = ec_daacs_treat$strata,
	treatment = ec_daacs_treat$TreatDAACS,
	response = as.integer(ec_daacs_treat$SuccessTerm1)

)

rbind(daacs.ec.treat, daacs.ec.control) |>
	ggplot(aes(x = ps, group = TreatLevels, color = TreatLevels)) +
	geom_density() +
	xlab('Propensity Score')

ps_weights <- psa::calculate_ps_weights(
	treatment = daacs.ec.treat$TreatDAACS,
	ps = daacs.ec.treat$ps,
	estimand = 'ATE'
)

lr_out <- glm(
	SuccessTerm1 ~ TreatDAACS,
	data = daacs.ec.treat,
	weights = ps_weights,
	family = binomial(link = 'logit'))
summary(lr_out)
