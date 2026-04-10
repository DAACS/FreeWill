library(dplyr)
library(ggplot2)

# https://ies.ed.gov/ncee/WWC/StudyFindings
# selected all from the filter fields
wwc <- read.csv('data/WWC-export-archive-2025-Jul-06-190323/Interventions_Studies_And_Findings.csv') |>
	dplyr::mutate(
		s_Study_Design = dplyr::recode(s_Study_Design,
									   `Randomized controlled trial` = "Randomized Controlled Trial")
	) |>
	dplyr::mutate(
		s_Study_Design = dplyr::na_if(s_Study_Design, '')
	)

table(wwc$s_Study_Design, useNA = 'ifany')

ggplot(wwc, aes(x = s_Study_Design)) +
	geom_bar() +
	geom_text(
		aes(label = scales::percent(after_stat(count) / sum(after_stat(count)) ) ),
		stat="count", #position = position_dodge(width = 1.7),
		hjust = -.1, size = 4,
	) +
	scale_y_continuous(expand = expansion(add = c(0, 1000))) +
	xlab('') +
	coord_flip() +
	theme_minimal()

rct <- wwc |>
	select('s_StudyID', "ReviewID", "i_InterventionID", "i_Intervention_Name", "i_Protocol", "i_Protocol_Version",
		   "i_Outcome_Domain", "i_NumStudiesMeetingStandards", "i_NumStudiesEligible",
		   'i_Delivery_Method_Individual', 'i_Delivery_Method_School', 'i_Delivery_Method_Small_Group',
		   'i_Delivery_Method_Whole_Class', 'i_Sample_Size_Intervention',
		   'i_Effectiveness_Rating', 's_Study_Design', 's_Study_Rating',
		   'f_Effect_Size_Study', 'f_Effect_Size_WWC', 'f_p_Value_Study', 'f_p_Value_WWC', 'f_Is_Statistically_Significant',
		   'f_L1_Unit_of_Analysis', 's_Purpose_of_Review',
		   's_Publication', 's_Publication_Date',
		   's_Citation'
	) |>
	filter(s_Study_Design %in% c('Randomized controlled trial', 'Randomized Controlled Trial'))

nrow(rct)
nrow(wwc)

table(wwc$s_Purpose_of_Review, useNA = 'ifany')

# table(rct$i_InterventionID, rct$s_Study_Rating, useNA = 'ifany')


table(wwc$s_Study_Design, useNA = 'ifany')


# WWC Standards
tab_standards <- table(rct$s_StudyID, rct$s_Study_Rating, useNA = 'ifany') |>
	as.data.frame() |>
	dplyr::rename(StudyID = Var1, Standard = Var2, Count = Freq) |>
	reshape2::dcast(StudyID ~ Standard, value.var = 'Count')

head(tab_standards)
tab_standards$n_evaluations <- apply(tab_standards[,-1], 1, FUN = sum)
tab_standards$percent_meet <- tab_standards$`Meets WWC standards without reservations` / tab_standards$n_evaluations
hist(tab_standards$percent_meet)
sum(tab_standards$percent_meet == 1) / nrow(tab_standards)

# Effects
tab_effect <- table(rct$s_StudyID, rct$i_Effectiveness_Rating, useNA = 'ifany') |>
	as.data.frame() |>
	dplyr::rename(StudyID = Var1, Effectiveness = Var2, Count = Freq) |>
	reshape2::dcast(StudyID ~ Effectiveness, value.var = 'Count')
tab_effect$n_evaluations <- apply(tab_effect[,-1], 1, FUN = sum)
tab_effect$has_effect <- tab_effect$n_evaluations - tab_effect$`No Discernible Effects`
mean(tab_effect$has_effect / tab_effect$n_evaluations)
head(tab_effect)

rct_effectiveness <- rct |>
	dplyr::filter(i_Effectiveness_Rating != '')
table(rct_effectiveness$i_Effectiveness_Rating, useNA = 'ifany')


length(unique(wwc$s_StudyID))
length(unique(rct$s_StudyID))

nrow(rct) / length(unique(wwc$i_InterventionID))

table(rct$s_Study_Rating, useNA = 'ifany') |> print() |> prop.table()

table(rct$i_Effectiveness_Rating, useNA = 'ifany') |> print() |> prop.table()
table(rct$s_Publication_Date, useNA = 'ifany')


