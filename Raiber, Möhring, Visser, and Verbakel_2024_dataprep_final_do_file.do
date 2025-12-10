*************************************************************
*
*
*
*Klara Raiber
* 
*Wage developments of informal caregivers and non-caregivers
*
*
*
*************************************************************
*Determine percentage of people in our data allowing matching
*use "mantelzorg_data.dta", clear

*gen Nomem_encr_crypt = nomem_encr_crypt

*merge 1:1 Nomem_encr_crypt using "H:\LISSkoppel.dta"
*tab geslacht _merge 


*use "H:\LISSkoppel.dta", clear


*merge m:m RINPERSOON using "H:\deeltijd.dta"
*keep if _merge == 3


*cd "H:\"

*save "reduceddeeltijd", replace

**************************************************************
cd "H:\"
clear
clear mata
set maxvar 32767



use "reduceddeeltijd.dta", clear

*include a count variable for to identify episodes
bysort RINPERSOON: gen episodes = _n
tab episodes

*make begin date a date variable
gen date_beg = date(AANVSECMDTF, "YMD")
format %tm date_beg
gen begin = mofd(date_beg) + 360 // 360 to make it similar to caregiving data
tab begin //


*make begin date a date variable
gen date_end = date(EINDSECMDTF, "YMD")
format %tm date_end
gen end = mofd(date_end) + 360 // 360 to make it similar to caregiving data
tab end // m
*start creating dummies with deeltijd factor for each episodes
forval i = 852/1091 {
	gen dum1_`i' = 0
	replace dum1_`i' = SECMDTF if `i' >= begin & `i' <= end
}

tab dum1_1025

*dummy per person - no difference between max and total (data represents all hours together)
forval i = 852/1082 {
	bysort RINPERSOON (episodes): egen deeltijd_`i' = max(dum1_`i')
}

*dummy per person - lagged 3 month
forval i = 852/1082 {
	local t = `i' + 3
 	bysort RINPERSOON (episodes): egen deeltijd_lag3_`i' = max(dum1_`t')
}

*dummy per person - lagged 6month
forval i = 852/1082 {
	local t = `i' + 6
 	bysort RINPERSOON (episodes): egen deeltijd_lag6_`i' = max(dum1_`t')
}


*dummy per person - lagged 9 month
forval i = 852/1082 {
	local t = `i' + 9
 	bysort RINPERSOON (episodes): egen deeltijd_lag9_`i' = max(dum1_`t')
}


drop dum1*
drop _merge
keep if episodes == 1

save "deeltijdtomerge", replace
*/
**********************************************************************************
use "mantelzorg_data.dta", clear

rename nomem_encr_crypt Nomem_encr_crypt // one is with upper and the other data with lower to make it one

*keep for now only imporant variables
keep Nomem_encr_crypt oplcat geslacht gebjaar var9_begin* var9_end* beginep_* endep* screening_v1 var3_?

*build care variables - for that reshape
unab mylist : *_1

foreach v of local mylist { 
	local stubs `"`stubs' `=substr("`v'",1,length("`v'")-2)'"'
}

reshape long `stubs', i(Nomem_encr_crypt) j(spell) string

*drop empty spells
drop if beginep == . & endep == . & var9_begin == . & var9_end == . &  spell != "_1"

*drop if begin of episode is before the birth year or 5 years later
gen beginepyear = year(beginep)
tab beginepyear

gen age_at_begin = beginepyear - gebjaar
tab age_at_begin

*check how many people in
tab spell 

bysort Nomem_encr_crypt: egen lowest_age_at_begin = min(age_at_begin)

keep if lowest_age_at_begin == . | lowest_age_at_begin > 5 
tab spell 
*drop if var3 is missing
tab var3

drop if var3 == 13 | var3 == 14 

tab spell 


*modify begin of episode and make first episode 0 (at some point there was a earlier begin in which is 360 was chosen and used for all the other dates as well; to keep it similar 360 is still used)
tab beginep 
gen date_begin_n = mofd(beginep) + 360
tab date_begin_n  //

*modify end of episode
gen date_end_n = mofd(endep) + 360
tab date_end_n
*generate date march as help
gen date_march = date("31mar2020", "DMY")
format date_march %td
*use date march as enddate if enddate is missing
replace date_end_n = mofd(date_march) + 360 if endep == .
tab date_end_n

*dummies per episode if they did care
forval i = 0/1082 {
	gen care_per_ep_`i' = 0
	replace care_per_ep_`i' = 1 if `i' >= date_begin_n & `i' <= date_end_n
}

tab care_per_ep_1021
tab care_per_ep_1082

*dummies per episode if partner cared
forval i = 0/1082 {
	gen partnercare_ep_`i' = 0
	replace partnercare_ep_`i' = 1 if `i' >= date_begin_n & `i' <= date_end_n & var3 == 1
	 bysort Nomem_encr_crypt (spell): egen partnercare_`i' = max(partnercare_ep_`i')
}

tab partnercare_1021
drop partnercare_ep_* 

*dummies per episode if child cared 
forval i = 0/1082 {
	gen childcare_ep_`i' = 0
	replace childcare_ep_`i' = 1 if `i' >= date_begin_n & `i' <= date_end_n & (var3 == 5 | var3 == 6)
	 bysort Nomem_encr_crypt (spell): egen childcare_`i' = max(childcare_ep_`i')
}

tab childcare_1025
drop childcare_ep_*

*Commulative conflict / counts up but is zero again after caregiving stopped
bysort Nomem_encr_crypt (spell): egen cumconflict_0 = max(care_per_ep_0) 
forval i = 1/1082 {
    local t = `i' - 1
	bysort Nomem_encr_crypt (spell): egen tussen_`i' = max(care_per_ep_`i') 
	bysort Nomem_encr_crypt (spell): gen cumconflict_`i' = 0
	bysort Nomem_encr_crypt (spell): replace cumconflict_`i' = cumconflict_`t' + tussen_`i' if tussen_`i' == 1
	}
drop tussen*



*dummies that stay at 1 after caregiving episode started
forval i = 0/1082 {
	gen caredep_`i' = 0
	replace caredep_`i' = 1 if `i' >= date_begin_n
	bysort Nomem_encr_crypt (spell): egen cared_`i' = max(caredep_`i') 
}
drop caredep_*

tab cared_1082

*dummies for how many month cared up to that moment per episode
bysort Nomem_encr_crypt (spell): egen duration_0 = max(care_per_ep_0) 

forval i = 1/1082 {
    local t = `i' - 1
	bysort Nomem_encr_crypt (spell): egen tussen_`i' = max(care_per_ep_`i') 
	bysort Nomem_encr_crypt (spell): gen duration_`i' = duration_`t' + tussen_`i'
	}
tab duration_1082
drop tussen*

*intensity per episode - highest intensity
forval i = 852/1082 {
	gen intensity_per_episode_`i' = 0
	replace intensity_per_episode_`i' = var9_begin if var9_begin > var9_end & care_per_ep_`i' == 1
	replace intensity_per_episode_`i' = var9_end if var9_end > var9_begin & care_per_ep_`i' == 1
	}
tab intensity_per_episode_911


*highest intensity per episode. If multiple episodes, take the sum - for maximum 3 episodes where we have information on intensity
forval i = 852/1082 {
	bysort Nomem_encr_crypt (spell): egen intensity_hours_max3_`i' = total(intensity_per_episode_`i')
	}
tab intensity_hours_max3_911

*intensity per episode - highest intensity - but including missing information on intensity
forval i = 852/1082 {
	gen intensity_per_episode2_`i' = 0
	replace intensity_per_episode2_`i' = var9_begin if var9_begin > var9_end & care_per_ep_`i' == 1
	replace intensity_per_episode2_`i' = var9_end if var9_end > var9_begin & care_per_ep_`i' == 1
	replace intensity_per_episode2_`i' = var9_end if var9_end > var9_begin & care_per_ep_`i' == 1
	replace intensity_per_episode2_`i' = . if var9_end == . & var9_begin == . & care_per_ep_`i' == 1
	}
tab intensity_per_episode2_911, m


forval i = 852/1082 {
	bysort Nomem_encr_crypt (spell): egen intensity_hours_all_`i' = total(intensity_per_episode2_`i') if intensity_per_episode2_`i' != . |  intensity_hours_max3_`i' < 8 
	}
tab intensity_hours_all_911, m



*at least on intense episode - not used anymore
*bysort Nomem_encr_crypt (spell): egen intenseepbe = max(var9_begin) // maximum intensity at beginning of any episode
*bysort Nomem_encr_crypt (spell): egen intenseepend = max(var9_end) // maximum intensity at end of any episode

*bysort Nomem_encr_crypt (spell): gen intense = 0
*bysort Nomem_encr_crypt (spell): replace intense = 1 if intenseepbe >= 9 | intenseepend >= 9  // now at least one intense spell but one could have mulitple low intensity spells at the same time? 
*tab intense

*indicator if more than 3 episodes; how many spells 
bysort Nomem_encr_crypt (spell): gen number_spells = _N

*keep each respondent only once
keep if spell == "_1"


*merge with deeltijd data
merge 1:1 Nomem_encr_crypt using "deeltijdtomerge.dta"

*only keep merged respondents
keep if _merge == 3
drop _merge

*check number of care and non-caregivers
tab screening_v1

save "deeltijd_with_care.dta", replace

***********************************************************************************
/*
*Append all wage data sets together
cd "H:\salaris datasets" // from BAANPRSMNDBEDRAGBUS (?) in April 2022
*
*First reduce all the datasets and only keep people potentially in the LISSpanel
*2001
use "sal2001.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2001_red", replace

*2002
use "sal2002.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2002_red", replace

*2003
use "sal2003.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2003_red", replace

*2004
use "sal2004.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2004_red", replace

*2005
use "sal2005.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2005_red", replace

*2006
use "sal2006.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2006_red", replace

*2007
use "sal2007.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2007_red", replace

*2008
use "sal2008.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2008_red", replace

*2009
use "sal2009.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2009_red", replace

*2010
use "sal2010.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2010_red", replace

*2011
use "sal2011.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2011_red", replace

*2012
use "sal2012.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2012_red", replace

*2013
use "sal2013.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2013_red", replace

*2014
use "sal2014.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2014_red", replace

*2015
use "sal2015.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2015_red", replace

*2016
use "sal2016.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2016_red", replace

*2017
use "sal2017.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2017_red", replace

*2018
use "sal2018.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2018_red", replace

*2019
use "sal2019.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2019_red", replace

*2020
use "sal2020.dta", clear

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

save "sal2020_red", replace

*****************
*append
append using sal2001_red sal2002_red sal2003_red sal2005_red sal2006_red sal2007_red sal2008_red sal2009_red sal2010_red sal2011_red sal2012_red ///
sal2013_red sal2014_red sal2015_red sal2016_red sal2017_red sal2018_red sal2019_red sal2020_red



save "H:\salarisALL.dta", replace
*/

**************************************************************************************
/*
***prep wage data
use "H:\salaris datasets\salarisALL.dta", clear

*include a count variable for to identify episodes
bysort RINPERSOON: gen episodes = _n
tab episodes

*make begin date a date variable
gen date_beg = date(AANVBAANPRSMNDBEDRAG, "YMD")
format %tm date_beg
gen begin = mofd(date_beg) + 360 // 360 to make it similar to caregiving data
tab begin 


*make begin date a date variable
gen date_end = date(EINDBAANPRSMNDBEDRAG, "YMD")
format %tm date_end
gen end = mofd(date_end) + 360 // 360 to make it similar to caregiving data
tab end //

*start creating dummies with deeltijd factor for each episodes
forval i = 852/1091 {
	gen dum1_`i' = 0
	replace dum1_`i' = BAANGESCHATMNDBEDRAGFISC if `i' >= begin & `i' <= end
}

tab dum1_1025

*dummy per person - no difference between max and total (data represents all hours together)
forval i = 852/1082 {
	bysort RINPERSOON (episodes): egen salaris_`i' = max(dum1_`i')
}

*dummy per person - no difference between max and total (data represents all hours together)
forval i = 852/1082 {
	local t = `i' + 3 
	bysort RINPERSOON (episodes): egen salaris_lag3_`i' = max(dum1_`t')
}

*dummy per person - no difference between max and total (data represents all hours together)
forval i = 852/1082 {
	local t = `i' + 6 
	bysort RINPERSOON (episodes): egen salaris_lag6_`i' = max(dum1_`t')
}

*dummy per person - no difference between max and total (data represents all hours together)
forval i = 852/1082 {
	local t = `i' + 9
	bysort RINPERSOON (episodes): egen salaris_lag9_`i' = max(dum1_`t')
}



drop dum1*
drop end
drop begin 
drop date_beg
drop date_end
*drop _merge
keep if episodes == 1

save "salaristomatch.dta", replace 
*/

********************************************************************************************
*merge it to the rest of the data

use "deeltijd_with_care.dta", clear

*make dataset smaller (for now)
*drop cw*
*drop cf*
*drop positie_201103-werving_201207


merge 1:1 Nomem_encr_crypt using "salaristomatch.dta"

tab _merge screening

*only keep merged respondents
keep if _merge == 3 
drop _merge

*check number of care and non-caregivers
tab screening_v1 // sample is reduced - check where lost - 3,963: 

save "deeltijdANDsalaris_with_care.dta", replace

*********************************************************************************************
*Children data set 
/*

use "G:\Bevolking\GBAHUISHOUDENSBUS\geconverteerde data\GBAHUISHOUDENS2020BUSV1.DTA"

rename rinpersoon RINPERSOON

drop if datumeindehh < "20001201" 

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

*include a count variable for to identify episodes
bysort RINPERSOON: gen episodes = _n
tab episodes


*make begin date a date variable
gen date_beg = date(datumaanvanghh, "YMD")
format %tm date_beg
gen begin = mofd(date_beg) + 360 // 360 to make it similar to caregiving data
tab begin // 


*make begin date a date variable
gen date_end = date(datumeindehh, "YMD")
format %tm date_end
gen end = mofd(date_end) + 360 // 360 to make it similar to caregiving data
tab end //

save "H:\children.dta", replace
*/

use "H:\children.dta", clear

*birth date of youngest child 
*drop birthdate
gen birthdate2 = date(gebjaarjongstekindhh + gebmaandjongstekindhh, "YM")
format %tm birthdate2
gen birthdate = mofd(birthdate2) + 360 // 360 to make it similar to caregiving data
tab birthdate // 


*start creating dummies with birth date of youngest child for each episodes
forval i = 852/1082 {
	gen dum1_`i' = 0
	replace dum1_`i' = birthdate if `i' >= begin & `i' <= end
}

tab dum1_1025


forval i = 852/1082 {
	gen agechild_`i' = `i' - dum1_`i' if dum1_`i' > 0
	gen dum_child_`i' = 99
	replace dum_child_`i' = 3 if agechild_`i' >= 180
	replace dum_child_`i' = 2 if agechild_`i' <= 179 & agechild_`i' >= 48
	replace dum_child_`i' = 1 if agechild_`i' <= 47
	
}

tab dum_child_899


*dummy per person - no difference between max and total (data represents all hours together)
forval i = 852/1082 {
	bysort RINPERSOON (episodes): egen children_`i' = min(dum_child_`i')
}

keep Nomem_encr_crypt children* episodes

*drop _merge
keep if episodes == 1

merge 1:1 Nomem_encr_crypt using "deeltijdANDsalaris_with_care.dta"

*only keep merged respondents
keep if _merge == 3
drop _merge

*check number of care and non-caregivers
tab screening_v1 
tab children_995

save "childrendeeltijdANDsalaris_with_care.dta", replace 


************************************************************************************
*partner variables AND socioeconomical category

/*
*first for everyone the occupation
use "partnerbus.dta", clear // identification nummer partner: RINPERSOONP // PARNTER2021BUSV1

gen partnerID =  RINPERSOONP

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge


save "partnerbusID.dta", replace

use "SECMBUS.dta", clear //SECMBUS2020V1

keep RINPERSOON SECM AANVSECM EINDSECM 

gen partnerID = RINPERSOON // recode to make clear it is partner ID

gen partnerSECM = SECM // mark as SECM of partner

gen partnernbeginSECM = AANVSECM // begin partner SECM

gen partnernendSECM = EINDSECM // end partner SECM

drop RINPERSOON SECM AANVSECM  EINDSECM

drop if partnernendSECM < "20001201"  // to make data set smaller

merge m:m partnerID using "partnerbusID.dta"
keep if _merge == 3
drop _merge

save "partnerbusIDSECM.dta", replace
*/
/*
use "SECMBUS.dta", clear //SECMBUS2020V1

keep RINPERSOON AANVSECM EINDSECM SECM

drop if EINDSECM < "20001201"  // to make data set smaller

merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

merge m:m RINPERSOON using "partnerbusIDSECM.dta"

save "SECMpartner.dta", replace
*/



use "SECMpartner.dta", clear

***SECM for respondents per month (not partner)
*make begin date a date variable
gen date_beg = date(AANVSECM, "YMD")
format %tm date_beg
gen begin = mofd(date_beg) + 360 // 360 to make it similar to caregiving data
tab begin 


*make begin date a date variable
gen date_end = date(EINDSECM, "YMD")
format %tm date_end
gen end = mofd(date_end) + 360 // 360 to make it similar to caregiving data
tab end //

*make SECM numerical

gen SECM2 = real(SECM)

*start creating dummies with SECM for each episodes
forval i = 852/1082 {
	gen dum1_`i' = .
	replace dum1_`i' = SECM2 if `i' >= begin & `i' <= end
}

tab dum1_1025, m

*include a count variable for to identify episodes
*drop episodes
bysort RINPERSOON: gen episodes = _n

*dummy per person minimum used (lowest value is the closest to working - if not missing)
forval i = 852/1082 {
	bysort RINPERSOON (episodes): egen SECM_`i' = min(dum1_`i')
}



***SECM for partner per month 
*make begin date a date variable partner episode
gen date_begS = date(partnernbeginSECM, "YMD")
format %tm date_begS
gen beginS = mofd(date_begS) + 360 // 360 to make it similar to caregiving data
tab beginS


*make begin date a date variable partner episode
gen date_endS = date(partnernendSECM, "YMD")
format %tm date_endS
gen endS = mofd(date_endS) + 360 // 360 to make it similar to caregiving data
tab endS //


*SECM for partner also has to be numerical
gen partnerSECM2 = real(partnerSECM)


*partner SECM in each epsiode
forval i = 852/1082 {
	gen dum2_`i' = .
	replace dum2_`i' = partnerSECM2 if `i' >= beginS & `i' <= endS // partners SECM 
}



*dummy per person minimum used (lowest value is the closest to working - if not missing)
forval i = 852/1082 {
	bysort partnerID (episodes): egen partnerSECM_`i' = min(dum2_`i')
}


*make begin date a date variable partner
gen date_begP = date(AANVANGPARTNER, "YMD")
format %tm date_begP
gen beginP = mofd(date_begP) + 360 // 360 to make it similar to caregiving data
tab beginP 


*make begin date a date variable
gen date_endP = date(EINDEPARTNER, "YMD")
format %tm date_endP
gen endP = mofd(date_endP) + 360 // 360 to make it similar to caregiving data
tab endP //

*start creating dummies for having a partner in the month per episode
forval i = 852/1082 {
	gen dum3_`i' = 0
	replace dum3_`i' = 1 if `i' >= beginP & `i' <= endP // having a partner
	
}


*putting partner and SECM together in one dummy
forval i = 852/1082 {
gen dum4_`i' = dum3_`i'
replace dum4_`i' = 2 if dum3_`i' == 1 & (partnerSECM_`i' == 11 | partnerSECM_`i' == 12)
replace dum4_`i' = 4 if dum3_`i' == 1 & (partnerSECM_`i' == 13 | partnerSECM_`i' == 14 | partnerSECM_`i' == 15)
}

tab dum4_899


*dummy per person maximum used as it reflects having a partner and yes if the partner had work in one of the epsiodes
forval i = 852/1082 {
	bysort RINPERSOON (episodes): egen partner_`i' = max(dum4_`i')
}

keep if episode == 1
keep Nomem_encr_crypt partner_* SECM_*

save "beforematchingpartnerSECM.dta", replace

merge 1:1 Nomem_encr_crypt using "childrendeeltijdANDsalaris_with_care.dta"

*only keep merged respondents
keep if _merge == 3
drop _merge

*check number of care and non-caregivers
tab screening_v1, m
tab children_995, m
tab partner_999, m
tab partner_999 screening_v1, m
save "partnerchildrendeeltijdANDsalaris_with_care.dta", replace

********************************************************************************************
*occupation variables + firm size

/*
*2001
use "G:\Arbeid\BAANKENMERKENBUS\2001\geconverteerde data\140930 BAANKENMERKENBUS 2001V3.dta", clear

rename rinpersoon RINPERSOON


*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 852/863 {
	
	local t = `i' - 851 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2001.dta", replace


*2002
use "G:\Arbeid\BAANKENMERKENBUS\2002\geconverteerde data\140930 BAANKENMERKENBUS 2002V3.dta", clear
 
rename rinpersoon RINPERSOON

*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 864/875 {
	
	local t = `i' - 863 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}



keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2002.dta", replace


*2003
use "G:\Arbeid\BAANKENMERKENBUS\2003\geconverteerde data\140930 BAANKENMERKENBUS 2003V3.dta" , clear
 
rename rinpersoon RINPERSOON

*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 876/887 {
	
	local t = `i' - 875 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt


save "baan2003.dta", replace

*2004
use "G:\Arbeid\BAANKENMERKENBUS\2004\geconverteerde data\140930 BAANKENMERKENBUS 2004V3.dta", clear
 
rename rinpersoon RINPERSOON

*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 888/899 {
	
	local t = `i' - 887 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2004.dta", replace

*2005
use "G:\Arbeid\BAANKENMERKENBUS\2005\geconverteerde data\140930 BAANKENMERKENBUS 2005V3.dta", clear 
 
rename rinpersoon RINPERSOON

*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 900/911 {
	
	local t = `i' - 899 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2005.dta", replace

*2006
use "G:\Arbeid\BAANKENMERKENBUS\2006\geconverteerde data\140930 BAANKENMERKENBUS 2006V3.dta", clear 
 
rename rinpersoon RINPERSOON


*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 912/923 {
	
	local t = `i' - 911 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2006.dta", replace

*2007
use "G:\Arbeid\BAANKENMERKENBUS\2007\geconverteerde data\140930 BAANKENMERKENBUS 2007V2.dta", clear 
 
rename rinpersoon RINPERSOON


*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 924/935 {
	
	local t = `i' - 923 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2007.dta", replace

*2008
use "G:\Arbeid\BAANKENMERKENBUS\2008\geconverteerde data\140930 BAANKENMERKENBUS 2008V3.dta", clear 
 
rename rinpersoon RINPERSOON


*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 936/947 {
	
	local t = `i' - 935 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2008.dta", replace

*2009
use "G:\Arbeid\BAANKENMERKENBUS\2009\geconverteerde data\140930 BAANKENMERKENBUS 2009V3.dta", clear 
 
rename rinpersoon RINPERSOON


*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 948/959 {
	
	local t = `i' - 947 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2009.dta", replace

*2010
use "G:\Arbeid\BAANKENMERKENBUS\2010\geconverteerde data\140930 BAANKENMERKENBUS 2010V3.dta", clear 
 
rename rinpersoon RINPERSOON


*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 960/971 {
	
	local t = `i' - 959 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2010.dta", replace


*2011
use "G:\Arbeid\BAANKENMERKENBUS\2011\geconverteerde data\140930 BAANKENMERKENBUS 2011V3.dta", clear 
 
rename rinpersoon RINPERSOON


*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 972/983 {
	
	local t = `i' - 971 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2011.dta", replace

*2012
use "G:\Arbeid\BAANKENMERKENBUS\2012\geconverteerde data\140930 BAANKENMERKENBUS 2012V2.DTA", clear 
 
rename rinpersoon RINPERSOON


*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 984/995 {
	
	local t = `i' - 983 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2012.dta", replace

*2013
use "G:\Arbeid\BAANKENMERKENBUS\2013\geconverteerde data\BAANKENMERKENBUS2013V2.DTA", clear
 
rename rinpersoon RINPERSOON


*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 996/1007 {
	
	local t = `i' - 995 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2013.dta", replace

*2014
use "G:\Arbeid\BAANKENMERKENBUS\2014\geconverteerde data\BAANKENMERKEN2014BUSV2.dta", clear 
 
rename rinpersoon RINPERSOON


*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 1008/1019 {
	
	local t = `i' - 1007 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2014.dta", replace

*2015
use "G:\Arbeid\BAANKENMERKENBUS\2015\geconverteerde data\BAANKENMERKENBUS2015V2.DTA", clear 
 
rename rinpersoon RINPERSOON


*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 1020/1031 {
	
	local t = `i' - 1019 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt
save "baan2015.dta", replace

*2016
use "G:\Arbeid\BAANKENMERKENBUS\geconverteerde data\BAANKENMERKENBUS2016V1.dta", clear 
 
rename rinpersoon RINPERSOON


*make firm id a nummeric
gen firmID = real(beidbaanid)

gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
forval i = 1032/1043 {
	
	local t = `i' - 1031 
	bysort firmID: egen firmsize_`i' = count(firmID) if startID <= `t' & endID >= `t' 
	
}

keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt
save "baan2016.dta", replace




*2017
use "H:\SPOLISBUS2017V2_red.dta", clear 


rename SDATUMAANVANGIKO aanvangbaanid
rename SDATUMEINDEIKO eindebaanid
rename SCAOSECTOR caosectorbaanid
rename SSECT sectbaanid
rename SBEID beidbaanid


gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
display c(current_time)
forval i = 1044/1055 {
	
	local t = `i' - 1043 
	bysort beidbaanid: egen firmsize1_`i' = count(beidbaanid) if startID <= `t' & endID >= `t' 
	
}
display c(current_time)

*summarize each month for individual 
forval i = 1044/1055 {
	local t = `i' - 1043 
	bysort RINPERSOON: egen firmsize_`i' = max(firmsize1_`i')
	drop firmsize1_`i'
}
display c(current_time)



keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2017.dta", replace


*2018
use "H:\SPOLISBUS2018V5_red.dta", clear


rename SDATUMAANVANGIKO aanvangbaanid
rename SDATUMEINDEIKO eindebaanid
rename SCAOSECTOR caosectorbaanid
rename SSECT sectbaanid
rename SBEID beidbaanid




gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric


*caculate firm size
display c(current_time)
forval i = 1056/1067 {
	
	local t = `i' - 1055
	bysort beidbaanid: egen firmsize1_`i' = count(beidbaanid) if startID <= `t' & endID >= `t' 
	
}
display c(current_time)

*summarize each month for individual 
forval i = 1056/1067 {
	local t = `i' - 1055 
	bysort RINPERSOON: egen firmsize_`i' = max(firmsize1_`i')
	drop firmsize1_`i'
}
display c(current_time)



keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt


save "baan2018.dta", replace

*2019
use "H:\SPOLISBUS2019V6_red.dta", clear


rename SDATUMAANVANGIKO aanvangbaanid
rename SDATUMEINDEIKO eindebaanid
rename SCAOSECTOR caosectorbaanid
rename SSECT sectbaanid
rename SBEID beidbaanid


gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric



*caculate firm size
display c(current_time)
forval i = 1068/1079 {
	
	local t = `i' - 1067
	bysort beidbaanid: egen firmsize1_`i' = count(beidbaanid) if startID <= `t' & endID >= `t' 
	
}
display c(current_time)

*summarize each month for individual 
forval i = 1068/1079 {
	local t = `i' - 1067 
	bysort RINPERSOON: egen firmsize_`i' = max(firmsize1_`i')
	drop firmsize1_`i'
}
display c(current_time)


keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt

save "baan2019.dta", replace


*2020
use "H:\SPOLISBUS2020V5_red.dta", clear

rename SDATUMAANVANGIKO aanvangbaanid
rename SDATUMEINDEIKO eindebaanid
rename SCAOSECTOR caosectorbaanid
rename SSECT sectbaanid
rename SBEID beidbaanid


gen startID = real(substr(aanvangbaanid, 5, 2)) // just keep month and  make it numeric

gen endID = real(substr(eindebaanid, 5, 2)) // just keep month and  make it numeric

*caculate firm size
display c(current_time)
forval i = 1080/1091 {
	
	local t = `i' - 1079
	bysort beidbaanid: egen firmsize1_`i' = count(beidbaanid) if startID <= `t' & endID >= `t' 
	
}
display c(current_time)

*summarize each month for individual 
forval i = 1080/1091 {
	local t = `i' - 1079 
	bysort RINPERSOON: egen firmsize_`i' = max(firmsize1_`i')
	drop firmsize1_`i'
}
display c(current_time)


keep firmsize* aanvangbaanid eindebaanid RINPERSOON caosectorbaanid

*merge with LISS koppel and only keep respondents in the LISS
merge m:m RINPERSOON using "H:\LISSkoppel.dta"
keep if _merge == 3
drop _merge

keep RINPERSOON aanvangbaanid eindebaanid caosectorbaanid firmsize* Nomem_encr_crypt


save "baan2020.dta", replace
*/

/*

use "baan2020.dta", clear

*append
append using baan2001 baan2002 baan2003 baan2004 baan2005 baan2006 baan2007 baan2008 baan2009 baan2010 baan2011 baan2012 ///
baan2013 baan2014 baan2015 baan2016 baan2017 baan2018 baan2019 



*put firmsize to all individual in all time points 

forval i = 852/1091 { 
	bysort RINPERSOON: egen firms_`i' = max(firmsize_`i')
	drop firmsize_`i'
	gen firmsize_`i' = firms_`i'
	drop firms_`i'
}


*episode indicator
bysort RINPERSOON: gen episodes = _n

*make begin date baan
gen date_beg = date(aanvangbaanid, "YMD")
format %tm date_beg
gen begin = mofd(date_beg) + 360 // 360 to make it similar to caregiving data
tab begin 


*make begin date a date variable
gen date_end = date(eindebaanid, "YMD")
format %tm date_end
gen end = mofd(date_end) + 360 // 360 to make it similar to caregiving data
tab end //


gen sectorind = real(caosectorbaanid)

replace sectorind = 3000 if sectorind > 3000
tab sectorind

*start creating dummies with sector each episodes
forval i = 852/1091 {
	gen dum1_`i' = .
	replace dum1_`i' = sectorind if `i' >= begin & `i' <= end
}

tab dum1_1025, m

*dummy per person - max - highest value overrules
forval i = 852/1091 {
	bysort RINPERSOON (episodes): egen sector_`i' = max(dum1_`i')
}
tab sector_1025


*lag sector as well
*lagged 3 month
forval i = 852/1082 {
	local t = `i' + 3
 	gen lag3sector_`i' = sector_`t'
	gen lag3firmsize_`i' = firmsize_`t'
}


forval i = 852/1082 {
	local t = `i' + 6
 	gen lag6sector_`i' = sector_`t'
	gen lag6firmsize_`i' = firmsize_`t'
}


forval i = 852/1082 {
	local t = `i' + 9
 	gen lag9sector_`i' = sector_`t'
	gen lag9firmsize_`i' = firmsize_`t'
}


keep if episodes == 1 

drop sector_1083-sector_1091

keep Nomem_encr_crypt sector_* lag3sector* lag6sector* lag9sector* lag3firmsize* lag6firmsize* lag9firmsize* firmsize*

save "beforematchingsector.dta", replace 

*/

use  "beforematchingsector.dta", clear
merge 1:1 Nomem_encr_crypt using "partnerchildrendeeltijdANDsalaris_with_care.dta"

drop _merge

save "sectorpartnerchildrendeeltijdANDsalaris_with_care", replace


**********************************************************************
/*
* partner deeltijd

use "partnerbusID.dta", clear
keep partnerID
sort partnerID
by partnerID: gen dup = cond(_N==1,0,_n)
keep if dup == 0

save "onlypartnerID", replace


use "H:\deeltijd.dta", clear

gen partnerID = RINPERSOON // recode to make clear it is partner ID

gen partnerDF = SECMDTF // mark as part-time factor of partner

gen partnernbeginDF = AANVSECMDTF // begin partner part-time factor

gen partnernendDF = EINDSECMDTF // end partner part-time factor

drop if AANVSECMDTF >= "20200401"

drop RINPERSOON SECMDTF AANVSECMDTF  EINDSECMDTF RINPERSOONS

save "partnerdeeltijd.dta", replace
use "partnerdeeltijd.dta", clear

merge m:1 partnerID using "onlypartnerID.dta"
keep if _merge == 3
drop _merge

drop dup

merge m:m partnerID using "partnerbusID.dta"

save "partnerbusIDDF.dta", replace
*/


/*
use "partnerbusIDDF.dta", clear

bysort RINPERSOON: gen episodes = _n
tab episodes


*make begin date  of part-time factor a date variable 
gen date_beg = date(partnernbeginDF, "YMD")
format %tm date_beg
gen begin = mofd(date_beg) + 360 // 360 to make it similar to caregiving data
tab begin //


*make begin date of  part-time factor a date variable
gen date_end = date(partnernendDF, "YMD")
format %tm date_end
gen end = mofd(date_end) + 360 // 360 to make it similar to caregiving data
tab end // m

*partner part-time factor in each epsiode
forval i = 852/1082 {
	gen dum2_`i' = 0
	replace dum2_`i' = partnerDF if `i' >= begin & `i' <= end // partners SECM 
}

tab dum2_1082

*dummy per person minimum used (lowest value is the closest to working - if not missing)
forval i = 852/1082 {
	bysort partnerID (episodes): egen partdt_`i' = max(dum2_`i')
}


*make begin date a date variable partner
gen date_begP = date(AANVANGPARTNER, "YMD")
format %tm date_begP
gen beginP = mofd(date_begP) + 360 // 360 to make it similar to caregiving data
tab beginP 


*make begin date a date variable
gen date_endP = date(EINDEPARTNER, "YMD")
format %tm date_endP
gen endP = mofd(date_endP) + 360 // 360 to make it similar to caregiving data
tab endP //



*start creating dummies for having a partner in the month per episode
forval i = 852/1082 {
	gen dum3_`i' = 0
	replace dum3_`i' = 1 if `i' >= beginP & `i' <= endP // having a partner
	
}

forval i = 852/1082 {
gen dum4_`i' = 0
replace dum4_`i' = partdt_`i' if dum3_`i' == 1
}


*dummy per person maximum used as it reflects having a partner and yes if the partner had work in one of the epsiodes
forval i = 852/1082 {
	bysort RINPERSOON (episodes): egen deeltijdpartner_`i' = max(dum4_`i')
}



tab deeltijdpartner_899

*episode indicator
keep if episodes == 1

keep deeltijdpartner_* Nomem_encr_crypt

save "beforematchingpartnerDT.dta", replace 
*/
use "beforematchingpartnerDT.dta", clear 
*include a count variable for to identify episodes

merge 1:1 Nomem_encr_crypt using  "sectorpartnerchildrendeeltijdANDsalaris_with_care"

tab deeltijdpartner_999 partner_999

tab partner_999

tab partner_999, m

*recoding partner variable
forval i = 852/1082 {
	replace partner_`i' = 2 if deeltijdpartner_`i' <= 0.87 & partner_`i' != 4 & partner_`i' != . & partner_`i' != 0 //part-time
	replace partner_`i' = 3 if deeltijdpartner_`i' > 0.87 & partner_`i' != 4  & partner_`i' != . & partner_`i' != 0 // full-time
	replace partner_`i' = 1 if deeltijdpartner_`i' == 0 & partner_`i' != 4 & partner_`i' != . & partner_`i' != 0 // partner has no part-time indicator (in case not selfemployed) -> not having a job 
}

tab partner_999

drop deeltijdpartner* 

save "sectorpartnerDTchildrendeeltijdANDsalaris_with_care.dta", replace



*********************************************************************************************
use "sectorpartnerDTchildrendeeltijdANDsalaris_with_care.dta", clear

*make fte to hours
forval i = 852/1082{
	gen hours_month_`i' = deeltijd_`i' * 173.33 // 173.33 is a 1 fte position
}
tab hours_month_924

*make fte to hours lag 3
forval i = 852/1082{
	gen hours_month_lag3_`i' = deeltijd_lag3_`i' * 173.33 // 173.33 is a 1 fte position
}
tab hours_month_lag3_924

*make fte to hours lag 6
forval i = 852/1082{
	gen hours_month_lag6_`i' = deeltijd_lag6_`i' * 173.33 // 173.33 is a 1 fte position
}
tab hours_month_lag6_924

*make fte to hours lag 9
forval i = 852/1082{
	gen hours_month_lag9_`i' = deeltijd_lag9_`i' * 173.33 // 173.33 is a 1 fte position
}
tab hours_month_lag9_924


*hourly wages
forval i = 852/1082 {
	gen hourly_wage_`i' = salaris_`i' / hours_month_`i'  // 173.33 is a 1 fte position
	replace hourly_wage_`i' = . if hourly_wage_`i' == 0
}
tab hourly_wage_924

*hourly wages lag 3
forval i = 852/1082 {
	gen hwage_lag3_`i' = salaris_lag3_`i' / hours_month_lag3_`i'  // 173.33 is a 1 fte position
	replace hwage_lag3_`i' = . if hwage_lag3_`i' == 0
}
tab hwage_lag3_924

*hourly wages lag 6
forval i = 852/1082 {
	gen hwage_lag6_`i' = salaris_lag6_`i' / hours_month_lag6_`i'  // 173.33 is a 1 fte position
	replace hwage_lag6_`i' = . if hwage_lag6_`i' == 0
}
tab hwage_lag6_924


*hourly wages lag 9
forval i = 852/1082 {
	gen hwage_lag9_`i' = salaris_lag9_`i' / hours_month_lag9_`i'  // 173.33 is a 1 fte position
	replace hwage_lag9_`i' = . if hwage_lag9_`i' == 0
}
tab hwage_lag9_924

tab screening


*keep and reshape
keep Nomem_encr_crypt screening_v1 number_spells oplcat geslacht gebjaar hourly_wage_* deeltijd_* salaris_* duration_* cared_* children_* partner_* SECM_* sector_* childcare_*  ///
hwage* cumconflict_* lag3sector* lag6sector* lag9sector* lag3firmsize* lag6firmsize* lag9firmsize* firmsize* intensity_hours_max3_* intensity_hours_all_* partnercare_*
drop salaris_lag* deeltijd_lag* 

*drop earlier caregiving information

drop cared_0-cared_851 
drop childcare_0-childcare_851
drop cumconflict_0-cumconflict_851
drop  duration_0-duration_851

*drop info after January 2020 - we do not know if they care later 
drop *_1081 
drop *_1082 



*exclude if screening question not answered (also to make reshape faster)
tab screening
keep if screening_v1 != . 

*exclude age selection here to also make reshaping quicker
tab gebjaar
drop if gebjaar <= 1941

tab screening

display c(current_time)

*reshape
reshape long hourly_wage_ deeltijd_ salaris_  duration_ cared_ children_ partner_ SECM_ sector_ childcare_ hwage_lag3_ hwage_lag6_ hwage_lag9_ cumconflict_ lag3sector_ lag6sector_ lag9sector_ ///
 lag3firmsize_ lag6firmsize_ lag9firmsize_ firmsize_ intensity_hours_max3_ intensity_hours_all_ partnercare_, i(Nomem_encr_crypt) j(month)

display c(current_time)

save "preprepdata.dta", replace
****
*add labels child variable
tab children_
tab childcare_

*label some variables 
label define children_ 1 "child under 4" 2 "child between 4 and 14" 3 "no child under 15" 
label values children_ children_
tab children_ 

/*
label define intense 0 "never intense" 1 "once intense care"
label values  intense intense
tab intense
*/

*adapt partner vairabale and add labels 
tab partner_, m
tab partnercare_, m
label define partner_ 0 "no parner" 1 "parnter without employment" 2 "partner with part-time job" 3 "partner with full-time job" 4 "partner is self-employed"
label values  partner_ partner_
*


keep if screening_v1 != . 

*categorize firm size => cbs categories 
label define catfirm 1 "below 10 employees" 2 "small company (10-99)" 3 "medium sized company (100-499)" 4 "big company (more than 500)"

*lagged by 3 months 
gen lag3catfirm = .
replace lag3catfirm = 1 if lag3firmsize_ < 10  // less than 10 people working
replace lag3catfirm = 2 if lag3firmsize_ >= 10 &  lag3firmsize_ <= 99  // small company 
replace lag3catfirm = 3 if lag3firmsize_ >= 100 &  lag3firmsize_ <= 499  // 100 to 499 medium sized
replace lag3catfirm = 4 if lag3firmsize_ >= 500 & lag3firmsize_ != .  // 500 or more big company
tab lag3catfirm, m

*lagged by 6 months 
gen lag6catfirm = .
replace lag6catfirm = 1 if lag6firmsize_ < 10  // less than 10 people working
replace lag6catfirm = 2 if lag6firmsize_ >= 10 &  lag6firmsize_ <= 99  // small company 
replace lag6catfirm = 3 if lag6firmsize_ >= 100 &  lag6firmsize_ <= 499  // 100 to 499 medium sized
replace lag6catfirm = 4 if lag6firmsize_ >= 500 & lag6firmsize_ != .  // 500 or more big company
tab lag6catfirm, m

*lagged by 9 months 
gen lag9catfirm = .
replace lag9catfirm = 1 if lag9firmsize_ < 10  // less than 10 people working
replace lag9catfirm = 2 if lag9firmsize_ >= 10 &  lag9firmsize_ <= 99  // small company 
replace lag9catfirm = 3 if lag9firmsize_ >= 100 &  lag9firmsize_ <= 499  // 100 to 499 medium sized
replace lag9catfirm = 4 if lag9firmsize_ >= 500 & lag9firmsize_ != .  // 500 or more big company
tab lag9catfirm, m


label values lag3catfirm catfirm 
label values lag6catfirm catfirm 
label values lag9catfirm catfirm 


tab gebjaar
gen cohorts = .
replace cohorts = 1 if gebjaar <= 1951
replace cohorts = 2 if gebjaar > 1951 & gebjaar <= 1961
replace cohorts = 3 if gebjaar > 1961 & gebjaar <= 1971
replace cohorts = 4 if gebjaar > 1971 & gebjaar <= 1981
replace cohorts = 5 if gebjaar > 1981 & gebjaar <= 1991
replace cohorts = 6 if gebjaar > 1991 

tab cohorts, m 

label define cohorts 1 "1951 or earlier" 2 "1952 to 1961" 3 "1962 to 1971" 4 "1972 to 1981" 5 "1982 to 1991" 6 "1992 or after"
label values  cohorts cohorts
tab cohorts

save "preprepdata_2.dta", replace

use "preprepdata_2.dta", clear

*numlabel, add

**************************************************************************
*MAIN predictors
**************************************************************************
*prepare time variables // gemiddeledgezien.nl/gemiddelde-leeftijd-afstuderen
gen erftime = (2000 - gebjaar) * 12 // how many month old at the beginning 2001 - 2000 because at beginning 2001 nobody had their birthday yet
tab erftime

tab oplcat, m
replace erftime = erftime - (16 * 12) if oplcat == 1 | 2
replace erftime = erftime - (18 * 12) if oplcat == 3
replace erftime = erftime - (19 * 12) if oplcat == 4
replace erftime = erftime - (21 * 12) if oplcat == 5
replace erftime = erftime - (22 * 12) if oplcat == 6
replace erftime = . if oplcat == .

tab erftime // potential experience at beginning of 2020

replace erftime = (month - 851) + erftime // more experience "older (higher value) in the data set"
tab erftime

tab erftime

*label erftime
 label variable erftime "Potential work experience in month"
 
*make a numeric id variables
encode Nomem_encr_crypt, gen(id)


**********************************
*care variable 
tab cared_
gen care_yesno = cared_
replace care_yesno = 0 if cumconflict_ == 0
replace care_yesno = 2 if cumconflict_ == 0 & duration_ > 0 
tab care_yesno cared_

label define care_yesno 0 "have-never cared" 1 "current caregivers" 2 "past caregivers"
label values  care_yesno care_yesno

label variable care_yesno "Overall caregiving"

**********************************
*variable duration in categories
tab duration care_yesno
*drop dur_cat
gen dur_cat = 0 if duration == 0
replace dur_cat = 1 if duration < 12 & duration > 0 & care_yesno == 1
replace dur_cat = 2 if duration >= 12 & duration <= 60 & care_yesno == 1
replace dur_cat = 3 if duration > 60 & care_yesno == 1
replace dur_cat = 4 if care_yesno == 2
tab dur_cat
*label
label define dur_cat 0 "have-never cared" 1 "cared less than a year" 2 "cared for one to five years" 3 "cared for more than five years" 4 "past caregivers"
label values  dur_cat dur_cat

*label variable duration
label variable dur_cat "Duration of caregiving"


**********************************
*variable intensity in categories
tab intensity_hours_all_ 
gen intense_cat = .
replace intense_cat = 0 if care_yesno == 0 & intensity_hours_all_ != .
replace intense_cat = 1 if intensity_hours_all_ > 0 & intensity_hours_all_ <= 7 &  intensity_hours_all_ != . & care_yesno == 1
replace intense_cat = 2 if intensity_hours_all_ > 7 &  intensity_hours_all_ != . & care_yesno == 1
replace intense_cat = 3 if care_yesno == 2
tab intense_cat, m

*label
label define intense_cat 0 "have-never cared" 1 "non-intensive caregivers" 2 "intensive caregivers" 3 "past caregivers"
label values  intense_cat intense_cat

*label variable duration
label variable intense_cat "Intensity of caregiving"

*******************************
*label geslacht into sex

label define sex 1 "men" 2 "women"
label values geslacht sex


*unemployment spells
gen unemployment_in_month = 1 if SECM_ == 21

tab unemployment_in_month
bysort id: egen unemployment = total(unemployment_in_month)

tab unemployment
label variable unemployment "Months unemployment"


*correct for inflation
gen obsyear = int(((month - 855)/12) + 2001) // 855 because of lagged for 3 month
tab  obsyear

*values are caculated from consumerindex from Statline: https://opendata.cbs.nl/statline - yearly data was used; 2001 was used as the base line
gen infhwage_lag3_ = hwage_lag3_
replace infhwage_lag3_ = hwage_lag3_ / 1.033 if obsyear == 2002
replace infhwage_lag3_ = hwage_lag3_ / 1.068 if obsyear == 2003
replace infhwage_lag3_ = hwage_lag3_ / 1.086 if obsyear == 2004
replace infhwage_lag3_ = hwage_lag3_ / 1.098 if obsyear == 2005
replace infhwage_lag3_ = hwage_lag3_ / 1.116 if obsyear == 2006
replace infhwage_lag3_ = hwage_lag3_ / 1.143 if obsyear == 2007
replace infhwage_lag3_ = hwage_lag3_ / 1.157 if obsyear == 2008
replace infhwage_lag3_ = hwage_lag3_ / 1.172 if obsyear == 2009
replace infhwage_lag3_ = hwage_lag3_ / 1.119 if obsyear == 2010
replace infhwage_lag3_ = hwage_lag3_ / 1.229 if obsyear == 2011
replace infhwage_lag3_ = hwage_lag3_ / 1.259 if obsyear == 2012
replace infhwage_lag3_ = hwage_lag3_ / 1.272 if obsyear == 2013
replace infhwage_lag3_ = hwage_lag3_ / 1.279 if obsyear == 2014
replace infhwage_lag3_ = hwage_lag3_ / 1.283 if obsyear == 2015
replace infhwage_lag3_ = hwage_lag3_ / 1.301 if obsyear == 2016
replace infhwage_lag3_ = hwage_lag3_ / 1.323 if obsyear == 2017
replace infhwage_lag3_ = hwage_lag3_ / 1.358 if obsyear == 2018
replace infhwage_lag3_ = hwage_lag3_ / 1.375 if obsyear == 2019
replace infhwage_lag3_ = hwage_lag3_ / 1.412 if obsyear == 2020



**************************************************************************
*missings
**************************************************************************

*make it a panel (STATA)
xtset id month


*exclude missings on march 2020 data

bysort id: egen evercared = max(cared_)
tab evercared
tab evercared screening_v1
drop if screening_v1 != 3 & evercared == 0
tab evercared screening_v1


*exclude if no lagged wages 
keep if hwage_lag3 != . 
bysort id: gen countwithsalary = _n // for numbers after deletion
tab countwithsalary 



*self-employed
tab month

*exclude afer selfemployment
bysort id: gen countvaselfemp_bef = _n // for numbers after deletion
tab countvaselfemp_bef 

*Month of first selfemployment
gen selfemp = month if SECM == 13 | SECM == 14
bysort Nomem_encr_crypt: egen firstmonthselfemp = min(selfemp)
tab firstmonthselfemp

*Selfemployment ever
bysort id: gen SELFemployed_1 = 1 if SECM == 13 | SECM == 14
replace SELFemployed_1 = 0  if SELFemployed_1 == .
bysort id: egen SELFemployed = max(SELFemployed_1)
tab SELFemployed //  12.66%

*exclude when experienced self-employment
keep if (month < firstmonthselfemp & SELFemployed == 1) | SELFemployed == 0

*count in between
bysort id: gen countvaselfemp_aft = _n // for numbers after deletion
tab countvaselfemp_aft

*keep only if closer to potential work experience
keep if erftime >= -24
tab erftime

*count in between
bysort id: gen count2years = _n // for numbers after deletion
tab count2years

*missings on education
keep if oplcat != . // 31 observations with missings on this variable
bysort id: gen countwithsalary_butwithoutedu = _n // for numbers after deletion
tab countwithsalary_butwithoutedu 

*exclude observartions if age in certain months is over 65
gen age_at_moment = (obsyear - gebjaar)
tab age

drop if age > 65


*count in between
bysort id: gen countageover65 = _n // for numbers after deletion
tab countageover65

****exclude observations after having a hourly wage of over 100 euros
bysort Nomem_encr_crypt: egen max_salary = max(hwage_lag3)
gen people_with_high_salary = hwage_lag3 if max_salary > 100
replace people_with_high_salary = 0 if people_with_high_salary == .
tab people_with_high_salary 

bysort Nomem_encr_crypt: gen above_100 = month if people_with_high_salary > 100
tab above_100

bysort Nomem_encr_crypt: egen first_month_above_100 = min(above_100)
tab first_month_above_100, m

keep if month < first_month_above_100 | first_month_above_100 == .

*count in between
bysort id: gen countover100 = _n // for numbers after deletion
tab countover100


xtdes // describe data set

save "final_data.dta", replace





