*************************************************************
*
*
*
*Klara Raiber
* 
*Wage developments of informal caregivers and non-caregivers
*
*Analysis
*
*************************************************************
clear

cd "H:\"

use "final_data.dta", clear



* do 20230317_analyse.do, nostop


*********************
****DESCRIPTIVES*****
*********************

********************
*values for table 1 - descriptive table 

asdoc bysort geslacht: sum hwage_lag3  erftime unemployment , save(Descriptives) replace 

asdoc bysort geslacht: tab1  care_yesno dur_cat intense_cat children partner_ lag3sector lag3catfirm, save(Descriptives) append

*level 2 variables (respondent level - thus not mean over all observations)
bysort geslacht: sum hwage_lag3  erftime unemployment, d
bysort geslacht: centile unemployment // for maximum 

*number of respondents
*make a count variable
bysort id: gen countvar = _n
tab countvar 
bysort geslacht: tab countvar

asdoc bysort geslacht: tab1 cohorts oplcat if countvar == 1, save(Descriptives) append

*cared at all
bysort id: egen maxcount = max(countvar) 
tab maxcount

tab duration if countvar == maxcount

*average months cared for

sum duration if countvar == maxcount & duration > 0


**********************
*sample for intensity models
tab countvar if intense_cat != .

**********************
*selection into caregiving - mean wages before caregiving started

*figure out 6 months before care
*6 months before a month with care
gen selection1 = (month - 6) if cared == 1

*6 months before the first month with care
bysort id: egen select = min(selection1) if evercared ==1

tab select

*mean potential work experience 6 month before caregiving started
sum erftime if month == select // 172


*variable including hourly wages for caregivers (6 month before caregiving) and for non-caregivers at mean work experience of caregivers 6 months before caregiving started
gen selection_hwage = .
replace selection_hwage = hourly_wage  if month == select & evercared == 1
replace selection_hwage = hourly_wage if erftime == 172 & evercared == 0
tab selection_hwage


*ttests
ttest selection_hwage if geslacht == 2, by(evercared) 
ttest selection_hwage if geslacht == 1, by(evercared) 

*******************graph on duration distribution**************	
gen year_dur = round(duration / 12)	
	
tab year_dur	
	
histogram year_dur if month == 865 & year_dur > 0 & year_dur <= 35, discrete percent xlabel(0(5)35) graphregion(color(white)) scheme(s1mono) xtitle("Caregiving duration in years in an early month") saving(hist1, replace)	
	
histogram year_dur if month == 1080 & year_dur > 0 & year_dur <= 35, discrete percent xlabel(0(5)35) graphregion(color(white)) scheme(s1mono) xtitle("Caregiving duration in years in a late month") saving(hist2, replace)	
	
	
graph combine hist1.gph hist2.gph, ycommon graphregion(color(white))	
graph export duration_hist.png, replace width(2000)	

*children cared for, check for R&R WES
tab childcare if care_yesno == 1 // in 11.49% of the person-month a child is cared for
tab children care_yesno // to check how much of caregiving overlaps with children in the household (children)

****************************
**********MODELS************
****************************
use "final_data.dta", clear

*log close
log using April18log, replace

*baseline growth curve model
xtmixed hwage_lag3  erftime || id: , cov(unstr) nolog

est store basemodel_0

*baseline growth curve model - time^2
xtmixed hwage_lag3 erftime c.erftime#c.erftime  || id: , cov(unstr) nolog

est store basemodel_1

*baseline growth curve model - time^3
xtmixed hwage_lag3 erftime c.erftime#c.erftime  c.erftime#c.erftime#c.erftime  || id: , cov(unstr) nolog

est store basemodel_2

lrtest basemodel_0 basemodel_1
lrtest basemodel_1 basemodel_2

*baseline growth curve model with time as random slope 
xtmixed hwage_lag3  erftime c.erftime#c.erftime c.erftime#c.erftime#c.erftime || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
est store slopemodel_0

lrtest basemodel_2 slopemodel_0




*Emty models with gender 

xtmixed hwage_lag3  i.geslacht##c.erftime##c.erftime c.erftime#c.erftime#c.erftime || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
*graph 
display c(current_time)
margins i.geslacht, at(erftime=(0(25)591))
display c(current_time)

marginsplot,  x(erftime) recast(line) graphregion(color(white)) ciopt(color(black%10)) yline(0, lcolor(black)) plot1opts(lcolor(black)) plot2opts(lcolor(gs8)) xlab(0 "0" 120 "120 (10)" 240 "240 (20)" 360 "360 (30)" 480 "480 (40)") title("Empty model", color(black)) ytitle("Predicted hourly wages in Euros") xtitle("Work experience in months (years in backets)") ylab(0 10 20 30 40 50 60) saving(men_overall, replace) legend(row(3))
graph export emptymodel.png, replace width(2000)



*********************
*****MEN - CARE***********
*********************
*MAIN MODEL - care yes no - 3 month lagged
display c(current_time)
xtmixed hwage_lag3 i.care_yesno##c.erftime##c.erftime c.erftime##c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputMen_care.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men care - 3 month) replace
display c(current_time)


*other reference category
xtmixed hwage_lag3 ib1.care_yesno##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputMen_care_otherreference.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men care - other reference) replace

*********************
*****MEN - Duration***********
*********************
*MAIN MODEL - duration - 3 month lagged
display c(current_time)
xtmixed hwage_lag3 i.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputMen_duration.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men duration - 3 month) replace
display c(current_time)

*other reference
xtmixed hwage_lag3 ib1.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputMen_duration_otherreference1.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men care - other reference 1) replace

*other reference
xtmixed hwage_lag3 ib2.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputMen_duration_otherreference2.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men care - other reference 2) replace

*********************
*****MEN - Intensity***********
*********************

display c(current_time)
xtmixed hwage_lag3 i.intense_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 &   intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputMen_intensity.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men duration - 3 month) replace
display c(current_time)


*other reference 
xtmixed hwage_lag3 ib1.intense_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 &   intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputMen_intensity_otherreference.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men intensity - other reference) replace

*********************
*****WOMEN - CARE***********
*********************
*MAIN MODEL - care yes no - 3 month lagged
display c(current_time)
xtmixed hwage_lag3 i.care_yesno##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat  if geslacht == 2 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputWom_care.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women care - 3 month) replace
display c(current_time)


*other reference category
xtmixed hwage_lag3 ib1.care_yesno##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat  if geslacht == 2 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputWom_care_otherreference.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women care - other reference) replace


*********************
*****WOMEN - Duration***********
*********************
*MAIN MODEL - duration - 3 month lagged
display c(current_time)
xtmixed hwage_lag3 i.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat  if geslacht == 2 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_duration.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - 3 month) replace
display c(current_time)

*other reference category
xtmixed hwage_lag3 ib1.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat  if geslacht == 2 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_duration_otherreference1.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - other reference1) replace

xtmixed hwage_lag3 ib2.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat  if geslacht == 2 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_duration_otherreference2.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - other reference2) replace

*********************
*****WOMEN - Intensity***********
*********************
display c(current_time)
xtmixed hwage_lag3 i.intense_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 2 &   intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_intensity.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - 3 month) replace
display c(current_time)

*other reference category
xtmixed hwage_lag3 ib1.intense_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 2 &   intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_intensity_otherreference.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - other reference) replace


*********************
*****Interaction SEX - Care*****
*********************

*MAIN MODEL - care yes no - 3 month
display c(current_time)
xtmixed hwage_lag3 i.care_yesno##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime  ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputsexdif_care.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Interaction care yes no - 3 months) replace
display c(current_time)

*graph
margins i.geslacht, at(erftime=(0(25)591) care_yesno=(0(2)2)) 
marginsplot, x(erftime) recast(line) graphregion(color(white)) ciopt(color(black%10)) plot1opts(lcolor(black)) plot2opts(lcolor(gs8))  plot3opts(lpattern("--") lcolor(black)) plot4opts(lpattern("--") lcolor(gs8))  yline(0, lcolor(black)) xlab(0 "0" 120 "120 (10)" 240 "240 (20)" 360 "360 (30)" 480 "480 (40)") title("Past caregiving: sex differences", color(black)) ytitle("Predicted hourly wages in Euros") xtitle("Work experience in months (years in brackets)") ylab(0 10 20 30 40 50 60 70) saving(interaction_intensity, replace) legend(row(4))
graph export interaction_pastcare.png, replace width(2000)


*********************
*****Interaction SEX - Duration *****
*********************

*MAIN MODEL - duration - 3 month
display c(current_time)
xtmixed hwage_lag3 i.dur_cat##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime  ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputsexdif_duration.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Interaction duration no - 3 months) replace
display c(current_time)

display c(current_time)
xtmixed hwage_lag3 ib1.dur_cat##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime  ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputsexdif_duration_otherref.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Interaction duration - other ref ) replace
display c(current_time)

*********************
*****Interaction SEX - Inensity *****
*********************

*MAIN MODEL - intensity - 3 month
display c(current_time)
xtmixed hwage_lag3 i.intense_cat##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputsexdif_intensity.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Interaction duration no - 3 months) replace
display c(current_time)

*graph
margins i.geslacht, at(erftime=(0(25)591) intense_cat=(0(2)2)) 
marginsplot, x(erftime) recast(line) graphregion(color(white)) ciopt(color(black%10)) plot1opts(lcolor(black)) plot2opts(lcolor(gs8))  plot3opts(lpattern("--") lcolor(black)) plot4opts(lpattern("--") lcolor(gs8))  yline(0, lcolor(black)) xlab(0 "0" 120 "120 (10)" 240 "240 (20)" 360 "360 (30)" 480 "480 (40)") title("Intensive caregiving: sex differences", color(black)) ytitle("Predicted hourly wages in Euros") xtitle("Work experience in months (years in brackets)") ylab(0 10 20 30 40 50 60 70) saving(interaction_intensity, replace) legend(row(4))
graph export interaction_intensity.png, replace width(2000)



****************************
*****Robustness Checks*****
***************************
log close
log using April19_2_robustness, replace

*******************************
*exclude people with later high wages

************MEN **************
*care yes/no
xtmixed hwage_lag3 i.care_yesno##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 & people_with_high_salary == 0 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputmen_care_excludehighearningpeople.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men - excluding high earning people) replace

*care duration
xtmixed hwage_lag3 i.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime  ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 & people_with_high_salary == 0  || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputmen_dur_excludehighearningpeople.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men - excluding high earning people) replace

*care intensity
xtmixed hwage_lag3 i.intense_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 &   intensity_hours_all_ != . & people_with_high_salary == 0  || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputmen_intens_excludehighearningpeople.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men - excluding high earning people) replace

************Women**************
*care yes/no
xtmixed hwage_lag3 i.care_yesno##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 2 & people_with_high_salary == 0 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_care_excludehighearningpeople.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - excluding high earning people) replace

*care duration
xtmixed hwage_lag3 i.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children  ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 2 & people_with_high_salary == 0 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_duration_excludehighearningpeople.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - excluding high earning people) replace

*care intensity
xtmixed hwage_lag3 i.intense_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 2 &   intensity_hours_all_ != . & people_with_high_salary == 0 || id: erftime c.erftime#c.erftime, cov(unstr) nolo
outreg2 using outputwom_intensity_excludehighearningpeople.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - excluding high earning people) replace

**********Interactions***************

*interactions gender - care yes/no
xtmixed hwage_lag3 i.care_yesno##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if people_with_high_salary == 0 || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputInteraction_care_excludehighearningpeople.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (interaction - excluding high earning people) replace

*interactions gender - duration
xtmixed hwage_lag3 i.dur_cat##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if people_with_high_salary == 0 || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputInteraction_duration_excludehighearningpeople.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (interaction - excluding high earning people) replace

*interactions gender - intensity
xtmixed hwage_lag3 i.intense_cat##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat  if intensity_hours_all_ != . & people_with_high_salary == 0 || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputInteraction_intensity_excludehighearningpeople.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (interaction - excluding high earning people) replace


**************************
*Inflation
************MEN **************
*care yes/no
xtmixed infhwage_lag3_ i.care_yesno##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1  || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputmen_care_correctedforinflation.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men - corrected for inflation) replace

*care duration
xtmixed infhwage_lag3_ i.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputmen_duration_correctedforinflation.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men - corrected for inflation) replace

*care intensity
xtmixed infhwage_lag3_ i.intense_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 &   intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputmen_intensity_correctedforinflation.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men - corrected for inflation) replace

************Women**************
*care yes/no
xtmixed infhwage_lag3_ i.care_yesno##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 2|| id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_care_correctedforinflation.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - corrected for inflation) replace

*care duration
xtmixed infhwage_lag3_ i.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children  ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 2 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_duration_correctedforinflation.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - corrected for inflation) replace

*care intensity
xtmixed infhwage_lag3_ i.intense_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 2 &   intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_intensity_correctedforinflation.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - corrected for inflation) replace

**********Interactions***************

*interactions gender - care yes/no
xtmixed infhwage_lag3_ i.care_yesno##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputInteraction_care_correctedforinflation.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (interaction - corrected for inflation) replace

*interactions gender - duration
xtmixed infhwage_lag3_ i.dur_cat##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputInteraction_duration_correctedforinflation.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (interaction - corrected for inflation) replace

*interactions gender - intensity
xtmixed infhwage_lag3_ i.intense_cat##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime  ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat  if intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputInteraction_intensity_correctedforinflation.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (interaction - corrected for inflation) replace


*******************************
*period instead of cohorts

gen rel_months = month - 850
tab rel_month 

gen periods = . 
replace periods = 1 if rel_month < 36
replace periods = 2 if rel_month >= 36 & rel_month < 72
replace periods = 3 if rel_month >= 72 & rel_month < 108
replace periods = 4 if rel_month >= 108 & rel_month < 144
replace periods = 5 if rel_month >= 144 & rel_month <  180
replace periods = 6 if rel_month >= 180
tab periods 


************MEN **************
*care yes/no
xtmixed hwage_lag3 i.care_yesno##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.periods ib6.oplcat if geslacht == 1  || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputmen_care_periodinsteadcohort.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men - periods instead of cohorts) replace

*care duration
xtmixed hwage_lag3 i.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.periods ib6.oplcat if geslacht == 1 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputmen_duration_periodinsteadcohort.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men - periods instead of cohorts) replace

*care hwage_lag3
xtmixed hwage_lag3 i.intense_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.periods ib6.oplcat if geslacht == 1 &   intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputmen_intensity_periodinsteadcohort.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men - periods instead of cohorts) replace

************Women**************
*care yes/no
xtmixed hwage_lag3 i.care_yesno##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.periods ib6.oplcat if geslacht == 2|| id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_care_periodinsteadcohort.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - periods instead of cohorts) replace

*care duration
xtmixed hwage_lag3 i.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children  ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.periods ib6.oplcat if geslacht == 2 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_duration_periodinsteadcohort.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - periods instead of cohorts) replace

*care intensity
xtmixed hwage_lag3 i.intense_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.periods ib6.oplcat if geslacht == 2 &   intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolo
outreg2 using outputwom_intensity_periodinsteadcohort.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - periods instead of cohorts) replace

**********Interactions***************

*interactions gender - care yes/no
xtmixed hwage_lag3 i.care_yesno##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.periods ib6.oplcat || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputinteraction_care_periodinsteadcohort.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (interaction - periods instead of cohorts) replace

*interactions gender - duration
xtmixed hwage_lag3 i.dur_cat##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.periods ib6.oplcat || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputinteraction_duration_periodinsteadcohort.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (interaction - periods instead of cohorts) replace

*interactions gender - intensity
xtmixed hwage_lag3 i.intense_cat##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.periods ib6.oplcat  if intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputinteraction_intensity_periodinsteadcohort.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (interaction - periods instead of cohorts) replace


********************************
* other cutpoint intensity 
gen intense_altern = .
replace intense_altern = 0 if care_yesno == 0 & intensity_hours_all_ != .
replace intense_altern = 1 if intensity_hours_all_ > 0 & intensity_hours_all_ <= 10 &  intensity_hours_all_ != . & care_yesno == 1
replace intense_altern = 2 if intensity_hours_all_ > 10 &  intensity_hours_all_ != . & care_yesno == 1
replace intense_altern = 3 if care_yesno == 2
tab intense_altern, m

* some checks for R&R WES

bysort geslacht: tab intensity_hours_all_ if intensity_hours_all_ > 0 // ten is a typical number to fill in for both sexes
bysort geslacht: tab intense_altern intense_cat // men 67% of earlier intensitve stay in this category/ same for women 


************MEN **************
*care hwage_lag3
xtmixed infhwage_lag3_ i.intense_altern##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 &   intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using output_othercutpointintensity.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men - other cutpoint intensity) replace

************Women**************
*care intensity
xtmixed hwage_lag3 i.intense_altern##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 2 &   intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using output_othercutpointintensity.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - other cutpoint intensity) append

**********Interactions***************

*interactions gender - intensity
xtmixed hwage_lag3 i.intense_altern##c.erftime##c.erftime##i.geslacht  c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat  if intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using output_othercutpointintensity.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (interaction - other cutpoint intensity) append

********************************
* other cutpoint duration

gen dur_altern = 0 if duration == 0
replace dur_altern = 1 if duration < 60 & duration > 0 & care_yesno == 1
replace dur_altern = 2 if duration >= 60 & duration <= 120 & care_yesno == 1
replace dur_altern = 3 if duration > 120 & care_yesno == 1
replace dur_altern = 4 if care_yesno == 2
tab dur_altern

************MEN **************
*care duration
xtmixed hwage_lag3 i.dur_altern##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using output_othercutpointduration.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men - other cutpoint duration) replace

************Women**************
*care duration
xtmixed hwage_lag3 i.dur_altern##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children  ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 2 || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using output_othercutpointduration.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - other cutpoint duration) append

**********Interactions***************
*interactions gender - duration
xtmixed hwage_lag3 i.dur_altern##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using output_othercutpointduration.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (interaction - other cutpoint duration) append


*************************************
*caregiving overall and duration with lower sample
************MEN **************
*care yes/no
xtmixed hwage_lag3 i.care_yesno##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 & intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputmen_care_lowersample.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men - lower sample) replace

*care duration
xtmixed hwage_lag3 i.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime  ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 1 & intensity_hours_all_ != .  || id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputmen_dur_lowersample.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Men - lower sample) replace

************Women**************
*care yes/no
xtmixed hwage_lag3 i.care_yesno##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 2 & intensity_hours_all_ != .|| id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_care_lowersample.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - lower sample) replace

*care duration
xtmixed hwage_lag3 i.dur_cat##c.erftime##c.erftime c.erftime#c.erftime#c.erftime ib3.children  ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if geslacht == 2 & intensity_hours_all_ != .|| id: erftime c.erftime#c.erftime, cov(unstr) nolog
outreg2 using outputwom_duration_lowersample.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (Women - lower sample) replace


**********Interactions***************

*interactions gender - care yes/no
xtmixed hwage_lag3 i.care_yesno##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if people_with_high_salary == 0 || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputInteraction_care_lowersample.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (interaction - lower sample) replace

*interactions gender - duration
xtmixed hwage_lag3 i.dur_cat##c.erftime##c.erftime##i.geslacht c.erftime#c.erftime#c.erftime ib3.children i.partner_ unemployment i.lag3sector ib4.lag3catfirm ib3.cohorts ib6.oplcat if intensity_hours_all_ != . || id: erftime c.erftime#c.erftime, cov(unstr) nolog // 
outreg2 using outputInteraction_duration_lowersample.xls, sideway dec(3) alpha(0.001, 0.01, 0.05) ctitle (interaction - lower sample) replace



log close
