* Based on code written for Gertler, Huckfeldt, and Trigari (2024), 
* "Temporary Layoffs, Loss-of-Recall, and Cyclical Unemployment 
* Dynamics," NBER WP 30134 and Graves, Huckfeldt, and Swanson 
* (2024), "The Labor Demand and Labor Supply Channels of Monetary 
* policy," NBER WP 31770. Please cite both papers if using.

clear all 
set more off

if "`c(username)'"== "USER1" {
	
	cd "$workdir"
	
	global xwalk "$workdir/xwalk"

	
}

if "`c(username)'"== "USER2" {
	
	cd "$workdir"
	
	global xwalk "$workdir/xwalk"
	
}

/*******************************************************************************
********************************************************************************

Comments: 
- We repliacate getFlows_2m_new.do, now exploiting CPSIDV instead of CPSIDP as 
  individual identifier. We report here the website description:
  
  CPSIDV is an IPUMS CPS-created variable that uniquely
  identifies individuals across CPS samples. In addition to linking records across
  the CPS 4-8-4 rotation pattern, CPSIDV only makes links between those records whose
  SEX and RACE values do not change and whose AGE values change in expected ways over
  time.
  CPSIDV is based on CPSIDP and so there are some structural similarities between
  them. The first six digits of CPSIDV are identical to CPSIDP - the four-digit year
  and two-digit month that the household was first in the CPS. Like CPSIDP, CPSIDV
  allows users to link a respondent appearing with a designated household roster line
  number (LINENO) across samples, based on the 4-8-4 rotation pattern.
  Only records that link using CPSIDP that also have consistent race and sex values
  and age values that increase at least one but not more than two years over the
  course of the 16-month CPS rotation are linkable using CPSIDV. 
  
********************************************************************************
*******************************************************************************/


***************************** Clean raw dataset ********************************

clear

#delimit;
use year month statefip mish wtfinl cpsidv age sex marst empstat ind1990 wnlook educ 
  whyunemp race durunemp whyabsnt asecflag using workingdata/cpsmb_ipums.dta, clear;
#delimit cr

*Drop respondents who are part of the ASEC oversample
drop if cpsidv == 0

keep if age >= 16

*Generate monthly dates
gen date = ym(year,month)
format date %tm

/*Adjust cpsipd inconsistencies: count_obs should be equal to 1 for every observation.
We report count_obs = 2 for some id*/
bys date cpsidv : egen count_obs = count(cpsidv) 
sort count_obs cpsidv date

/*We drop observations from the ASEC sample. In this way, we keep only observations
  from the Basic Monthly Files*/
drop if asecflag == 1

*Set panel
xtset cpsidv date

*Consolidate empstat to E,U,N. We isolate case NIU and in Armed Forces 
gen emp     = ""
replace emp = "U" if empstat >= 20 & empstat <= 22
replace emp = "N" if empstat >= 30
replace emp = "E" if empstat >= 10 & empstat <= 12
replace emp = "M" if empstat == 00 | empstat == 01 //obs out of our universe

*We want to drop observations that are out of universe
drop if emp == "M"

*Generate lagged variables 
bys cpsidv : gen F_emp = emp[_n+1]
bys cpsidv : gen tdiffF = date[_n+1] - date // calculate how many months before is previous observation

*We drop observations employed in Armed Forces and then merge with our ind1990-to-10sectors crosswalk
rename ind1990 ind19900

merge m:1 ind19900 using "$xwalk/xwalk_10cats", keepusing(ind_names0 ind_names0_n) gen(merge_ind) // Merging for t 
drop if merge_ind==2
drop merge_ind 

*We generate one period leads for industry sector, weight and statefip
sort cpsidv date
bys cpsidv : gen ind_names1_n = ind_names0_n[_n+1]
rename wtfinl wtfinl0
sort cpsidv date
bys cpsidv : gen wtfinl1 = wtfinl0[_n+1]
rename statefip statefip0
bys cpsidv : gen statefip1 = statefip0[_n+1]

*We drop missing data
replace F_emp = "" if tdiffF != 1 //this line removes employment status transitions at the extremes of the rotation
drop if emp == ""
drop if F_emp == ""

rename emp emp0
rename F_emp emp1

drop age sex race marst empstat durunemp whyunemp wnlook educ tdiff whyabsnt ind19900 ind_names0 mish asecflag count_obs 

order date year month statefip* cpsidv wtfinl* emp* ind_names*

save workingdata/cpsidv/cpsmb_ipums_proc.dta, replace


************************ Create monthly datasets *******************************

/*We need to work out industry sectors transitions besides employment status transitions.
Given the size of the dataset, we create monthly dataset in order to be more agile 
in running the codes. */
clear all 

forvalues year_lcl = 1976/2024 {
forvalues month_lcl = 1/12 {

di "`year_lcl', `month_lcl'"

use workingdata/cpsidv/cpsmb_ipums_proc.dta if year==`year_lcl' & month==`month_lcl'

local date_lcl = `year_lcl'*100 + `month_lcl'

sort year month
save workingdata/cpsidv/monthlydata/cpsb`date_lcl'.dta, replace 

} // month loop
} // year loop

********************************************************************************




********** Create employment status / industry sector transitions **************
clear all

local first = 197601
local lastRelease = 202412

local x = `first'

while `x' <= `lastRelease'-1 {
	quietly {
		
		use workingdata/cpsidv/monthlydata/cpsb`x', replace

		gen emp2 = emp0 + emp1 // check change in employment status
		
		replace wtfinl0 = 0 if wtfinl0 == .
		replace wtfinl1 = 0 if wtfinl1 == .
		gen weight = (wtfinl0+wtfinl1)/2
		
		drop if ind_names0_n == 0 & emp0 != "N" //given previous command, people s.t. ind19901 == 0 have ind19900 == 0
		
		*EU flows: replace sector in t+1 with sector in t if different
		replace ind_names1_n = ind_names0_n if ind_names0_n != ind_names1_n & emp2 == "EU"
		
		*EN flows: replace sector in t+1 with sector in t if different
		replace ind_names1_n = ind_names0_n if ind_names0_n != ind_names1_n & emp2 == "EN"
		
		*UU flows: replace sector in t+1 with sector in t if different
		replace ind_names1_n = ind_names0_n if ind_names0_n != ind_names1_n & emp2 == "UU"
		
		*UN flows: replace sector in t+1 with sector in t if different
		replace ind_names1_n = ind_names0_n if ind_names0_n != ind_names1_n & emp2 == "UN"
		
		*NU flows: replace sector in t+1 with sector in t if different
		replace ind_names1_n = ind_names0_n if ind_names0_n != ind_names1_n & emp2 == "NU"
		
		*NN flows: replace sector in t+1 with sector in t if different
		replace ind_names1_n = ind_names0_n if ind_names0_n != ind_names1_n & emp2 == "NN"

		save workingdata/cpsidv/temporary_file_1, replace

		levelsof ind_names0_n, local(sectors)

		foreach sec of local sectors {
			
			use workingdata/cpsidv/temporary_file_1, clear
			
			keep if ind_names0_n == `sec'

			sort emp2 ind_names1_n statefip0 // STATE FIP //
			egen double flows = sum(weight), by(emp2 ind_names1_n statefip0)
			quietly by emp2 ind_names1_n statefip0 :  gen duplic = cond(_N==1,0,_n)
			drop if duplic > 1

			*rename month month_interview
			*egen month = min(month_interview)
			
			keep emp0 emp1 emp2 ind_names1_n statefip0 flows year month
			
			save workingdata/cpsidv/temporary_file_2, replace
			
			tempfile total_ total_E total_U total_N EE EU EN UE UU NN NU UN NE 

			** Aggregate flows (From any E U N to any E U N M) **

			use workingdata/cpsidv/temporary_file_2, clear
			
			collapse year month (sum) flows, by(statefip0)
			rename flows total_flows
			label var total_flows "Total Flows from any E U N in t to any E U N M in t+1, by state"
			save `total_', replace

			** Total E **

			use workingdata/cpsidv/temporary_file_2, clear
			
			keep if emp0=="E" & emp1!="M" // Our base: people for which we know their status in t+1.
			
			count
			if r(N) > 0 {

			collapse year month (sum) flows, by(statefip0)
			rename flows total_employed
			label var total_employed "Total Employed at time T, by state, given status is available in t+1"
			save `total_E', replace
			
			}
			

			** Total U **

			use workingdata/cpsidv/temporary_file_2, clear
			
			keep if emp0=="U" & emp1!="M"
			
			count
			if r(N) > 0 {
			
			collapse year month (sum) flows, by(statefip0)
			rename flows total_unemployed
			label var total_unemployed "Total Unemployed at time T, by state, given status is available in t+1"
			save `total_U', replace
			
			}
			
			** Total N **

			use workingdata/cpsidv/temporary_file_2, clear

			keep if emp0=="N" & emp1!="M"
			
			count
			if r(N) > 0 {
			
				collapse year month (sum) flows, by(statefip0)
				rename flows total_inactive
				label var total_inactive "Total NILF at time T, by state, given status is available in t+1"
				save `total_N', replace
				
			} 
			

			** EMPLOYMENT TO EMPLOYMENT **

			use workingdata/cpsidv/temporary_file_2, clear
			
			keep if emp2=="EE"
			
			count
			if r(N) > 0 {
			
			replace ind_names1_n = 99 if missing(ind_names1_n)

			drop emp1 emp2
			reshape wide flows, i(emp0 statefip0) j(ind_names1_n)

			drop emp0

			forvalues i=10/11 {
					capture rename flows`i' EE_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' EE_flows`i'
				}
			
			isvar flows99
			local flows99present : word count `r(varlist)' 
				
			if `flows99present'==1 { // Checking if flows99 present; if it is: distributing flows99 to all sectoral flows, according to their relative weights.
				egen total_flows = rowtotal(EE_flows*)
				forvalues i=10/11 {
					capture gen weight_`i' = EE_flows`i' / total_flows
					capture replace EE_flows`i' = EE_flows`i' + (flows99*weight_`i')
				}
				forvalues i=0/9 {
					capture gen weight_`i' = EE_flows`i' / total_flows
					capture replace EE_flows`i' = EE_flows`i' + (flows99*weight_`i')
				}
				drop weight* total_flows flows99
			}
			
			save `EE', replace
			
			}

			** EMPLOYMENT TO UNEMPLOYMENT **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="EU"
				
				count
			    if r(N) > 0 {
				
				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0 statefip0) j(ind_names1_n)

				drop emp0
				
				forvalues i=10/11 {
					capture rename flows`i' EU_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' EU_flows`i'
				}
				
				isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1 {
					egen total_flows = rowtotal(EU_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = EU_flows`i' / total_flows
						capture replace EU_flows`i' = EU_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = EU_flows`i' / total_flows
						capture replace EU_flows`i' = EU_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
				}
				
				save `EU', replace
			}
			
			}

			** UNEMPLOYMENT TO EMPLOYMENT **

			use workingdata/cpsidv/temporary_file_2, clear
			
			keep if emp2=="UE"
			
			count
			if r(N) > 0 {

			replace ind_names1_n = 99 if missing(ind_names1_n)

			drop emp1 emp2
			reshape wide flows, i(emp0 statefip0) j(ind_names1_n)
			
			drop emp0

			forvalues i=10/11 {
					capture rename flows`i' UE_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' UE_flows`i'
				}
			
			isvar flows99
			local flows99present : word count `r(varlist)' 
				
			if `flows99present'==1  {
				egen total_flows = rowtotal(UE_flows*)
				forvalues i=0/9 {
					capture gen weight_`i' = UE_flows`i' / total_flows
					capture replace UE_flows`i' = UE_flows`i' + (flows99*weight_`i')
				}
				forvalues i=10/11 {
					capture gen weight_`i' = UE_flows`i' / total_flows
					capture replace UE_flows`i' = UE_flows`i' + (flows99*weight_`i')
				}
				drop weight* total_flows flows99
			}
			
			save `UE', replace
			
			}

			** UNEMPLOYMENT TO UNEMPLOYMENT **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="UU"
				
				count
			    if r(N) > 0 {

				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0 statefip0) j(ind_names1_n)

				drop emp0

				forvalues i=10/11 {
					capture rename flows`i' UU_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' UU_flows`i'
				}
				
                isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1  { // Checking if flows99 present; if it is: distributing flows99 to all sectoral flows, according to their relative weights.
					egen total_flows = rowtotal(UU_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = UU_flows`i' / total_flows
						capture replace UU_flows`i' = UU_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = UU_flows`i' / total_flows
						capture replace UU_flows`i' = UU_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
				}
			
				save `UU', replace
			}
			
			}
			
			
		    ** UNEMPLOYMENT TO INACTIVES **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="UN"
				
				count
			    if r(N) > 0 {

				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0 statefip0) j(ind_names1_n)

				drop emp0

				forvalues i=10/11 {
					capture rename flows`i' UN_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' UN_flows`i'
				}
				
                isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1  { // Checking if flows99 present; if it is: distributing flows99 to all sectoral flows, according to their relative weights.
					egen total_flows = rowtotal(UN_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = UN_flows`i' / total_flows
						capture replace UN_flows`i' = UN_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = UN_flows`i' / total_flows
						capture replace UN_flows`i' = UN_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
				}
			
				save `UN', replace
			}
			
			}
			 
			
			*INACTIVES TO INACTIVES **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="NN"
				
				count
			    if r(N) > 0 {

				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0 statefip0) j(ind_names1_n)

				drop emp0

				forvalues i=10/11 {
					capture rename flows`i' NN_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' NN_flows`i'
				}
				
                isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1  { // Checking if flows99 present; if it is: distributing flows99 to all sectoral flows, according to their relative weights.
					egen total_flows = rowtotal(NN_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = NN_flows`i' / total_flows
						capture replace NN_flows`i' = NN_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = NN_flows`i' / total_flows
						capture replace NN_flows`i' = NN_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
				}
			
				save `NN', replace
			}
			
			}
			
			
		    ** EMPLOYMENT TO INACTIVES **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="EN"
				
				count
			    if r(N) > 0 {

				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0 statefip0) j(ind_names1_n)

				drop emp0

				forvalues i=10/11 {
					capture rename flows`i' EN_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' EN_flows`i'
				}
				
                isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1  { // Checking if flows99 present; if it is: distributing flows99 to all sectoral flows, according to their relative weights.
					egen total_flows = rowtotal(EN_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = EN_flows`i' / total_flows
						capture replace EN_flows`i' = EN_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = EN_flows`i' / total_flows
						capture replace EN_flows`i' = EN_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
				}
			
				save `EN', replace
			}
			
			}

			/** EMPLOYMENT FLOWS TO NIU **
			
			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="EM" // all flows from e to miss
				
				count
			    if r(N) > 0 {
				
				collapse year month (sum) flows, by(statefip0)
				rename flows flows_e_to_NIU
				label var flows_e_to_NIU "Flows from E to NIU"

				save `e_to_NIU', replace
			}
			
			}*/

			/*** EMPLOYMENT FLOWS TO INACTIVES **
			
			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="EN" // all flows from e to inactive
				
				count
			    if r(N) > 0 {
				
				collapse year month (sum) flows, by(statefip0)
				rename flows flows_e_to_inactives
				label var flows_e_to_inactives "Flows from E to NILF"

				save `e_to_inactives', replace
			}
			
			}*/
		
		    /** INACTIVES TO EMPLOYMENT FLOWS **
			
			use workingdata/cpsidv/temporary_file_2, clear
                
            capture {
			
                keep if emp2 == "NE" // all flows from e to inactive
				
				count
			    if r(N) > 0 {
				
                collapse year month (sum) flows, by(statefip0)
                rename flows flows_inactives_to_e
                label var flows_inactives_to_e "Flows from NILF to e"

                save `inactives_to_e', replace
				
			}
			
			else {
					
				gen flows_inactives_to_e = .
				label var flows_inactives_to_e "Flows from NILF to e"

                save `inactives_to_e', replace
					
				}
			
            }*/
			
			/** INACTIVES TO UNEMPLOYMENT FLOWS **
			
			use workingdata/cpsidv/temporary_file_2, clear
                
            capture {
			
                keep if emp2 == "NU" // all flows from u to inactive
				
				count
			    if r(N) > 0 {
				
                collapse year month (sum) flows, by(statefip0)
                rename flows flows_inactives_to_u
                label var flows_inactives_to_u "Flows from NILF to u"

                save `inactives_to_u', replace
				
			}
			
			else {
					
				gen flows_inactives_to_u = .
				label var flows_inactives_to_u "Flows from NILF to u"

                save `inactives_to_u', replace
					
				}
			
            }*/
			
			
			*INACTIVES TO UNEMPLOYMENT by sector of destination**

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="NU"
				
				count
			    if r(N) > 0 {

				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0 statefip0) j(ind_names1_n)

				drop emp0

				forvalues i=10/11 {
					capture rename flows`i' NU_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' NU_flows`i'
				}
				
                isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1  { // Checking if flows99 present; if it is: distributing flows99 to all sectoral flows, according to their relative weights.
					egen total_flows = rowtotal(NU_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = NU_flows`i' / total_flows
						capture replace NU_flows`i' = NU_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = NU_flows`i' / total_flows
						capture replace NU_flows`i' = NU_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
				}
			
				save `NU', replace
			}
			
			}
			
			
			** INACTIVES TO EMPLOYMENT by sector of destination **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
			
				keep if emp2=="NE"
				
				count
				if r(N) > 0 {
				
				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0 statefip0) j(ind_names1_n)

				drop emp0
				
				forvalues i=10/11 {
					capture rename flows`i' NE_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' NE_flows`i'
				}
				
				isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1 {
					egen total_flows = rowtotal(NE_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = NE_flows`i' / total_flows
						capture replace NE_flows`i' = NE_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = NE_flows`i' / total_flows
						capture replace NE_flows`i' = NE_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
					
				}
				
				save `NE', replace
				
				}
				
				else {
				
				  forvalues i = 10/11 {
				     gen NE_flows`i' = .
				    }
				  
				  forvalues i = 0/9 {
				     gen NE_flows`i' = .
				    }
				  
				  save `NE', replace 
				
				 }
			
			}
			
			/** UNEMPLOYMENT FLOWS TO NIU **
			
			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="UM" // all flows from U to miss
				
				count
			    if r(N) > 0 {
				
				collapse year month (sum) flows, by(statefip0)
				rename flows flows_u_to_NIU
				label var flows_u_to_NIU "Flows from U to NIU"

				save `u_to_NIU', replace
			} 
			
			else {
					
				gen flows_u_to_NIU = .
				label var flows_u_to_NIU "Flows from U to NIU"

                save `u_to_NIU', replace
					
				}
			
			}*/

			/** UNEMPLOYMENT FLOWS TO INACTIVES **
			
			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="UN" // all flows from u to inactives
				
				count
			    if r(N) > 0 {
				
				collapse year month (sum) flows, by(statefip0)
				rename flows flows_u_to_inactives
				label var flows_u_to_inactives "Flows from U to NILF"

				save `u_to_inactives'', replace
			}
			
			else {
					
				gen flows_u_to_inactives = .
				label var flows_u_to_inactives "Flows from U to NILF"

                save `u_to_inactives', replace
					
				}
			
			
			
			}*/
			
			/** ALL FLOWS TO NIU **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="EM"| emp2=="UM" | emp2 =="NM" // all flows to miss
				
				count
			    if r(N) > 0 {
				
				collapse year month (sum) flows, by(statefip0)
				rename flows flows_to_NIU
				label var flows_to_NIU "Flows from E/U/N to NIU"

				save `NIU', replace
			}
			
			}*/

			/** ALL FLOWS TO INACTIVES **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture {
				keep if emp2=="EN"| emp2=="UN" | emp2 =="NN" // all flows to inactives
				
				count
			    if r(N) > 0 {
				
				collapse year month (sum) flows, by(statefip0)
				rename flows flows_to_inactive
				label var flows_to_inactive "Flows from E/U/N to Inactive"

				save `inactive', replace
			}
			
			}*/

			capture merge 1:1 year month statefip0 using `UE', nogen
			capture merge 1:1 year month statefip0 using `EU', nogen
			capture merge 1:1 year month statefip0 using `EE', nogen
			capture merge 1:1 year month statefip0 using `UU', nogen
			*capture merge 1:1 year month statefip0 using `e_to_NIU', nogen
			*capture merge 1:1 year month statefip0 using `u_to_NIU', nogen
			*capture merge 1:1 year month statefip0 using `e_to_inactives', nogen
			*capture merge 1:1 year month statefip0 using `u_to_inactives', nogen
			*capture merge 1:1 year month statefip0 using `NIU', nogen
			*capture merge 1:1 year month statefip0 using `inactive', nogen
			capture merge 1:1 year month statefip0 using `total_', nogen
			capture merge 1:1 year month statefip0 using `total_E', nogen
			capture merge 1:1 year month statefip0 using `total_U', nogen
			*capture merge 1:1 year month statefip0 using `inactives_to_e', nogen
			*capture merge 1:1 year month statefip0 using `inactives_to_u', nogen
			capture merge 1:1 year month statefip0 using `NE', nogen
			capture merge 1:1 year month statefip0 using `total_N', nogen
			capture merge 1:1 year month statefip0 using `NN', nogen
			capture merge 1:1 year month statefip0 using `NU', nogen
			capture merge 1:1 year month statefip0 using `UN', nogen
			capture merge 1:1 year month statefip0 using `EN', nogen
			
			if `x' == `first' {
				save workingdata/cpsidv/flows_`sec'_state, replace
			}
			else {
				append using workingdata/cpsidv/flows_`sec'_state
				save workingdata/cpsidv/flows_`sec'_state, replace
			}
		}
		
		local x = `x' + 1
		if (`x'-13)/100 == int((`x'-13)/100) {
			local x = `x' + 88
			noisily display (`x'-1)/100
			}
		}
	else {
		local x = `x' + 1
		if (`x'-13)/100 == int((`x'-13)/100) {
			local x = `x' + 88
			noisily display (`x'-1)/100
			}
	}
}


*All Flows Combined
forvalues x= 0/11 { 
	
	use workingdata/cpsidv/flows_`x'_state, clear
	capture drop ind_names1_n emp0 emp1 emp2 flows
	gen previous_sector = `x'
	
	capture order previous_sector EE* EU* EN* UU* UE* UN* NN* NE* NU* total_employed total_unemployed total_inactive
	
	if `x' == 0 {
			save final_data/cpsidv/all_flows_state, replace
		}
		else {
			append using final_data/cpsidv/all_flows_state
			save final_data/cpsidv/all_flows_state, replace
		}
	
}

order statefip0 year month previous_sector EE* EU* EN* UU* UE* UN* NN* NU* NE*
save final_data/cpsidv/all_flows_state, replace

********************************************************************************


*---- Create national time series data ----*

*Create employment status / industry sector transitions
clear all

local first = 197601
local lastRelease = 202412

local x = `first'

while `x' <= `lastRelease'-1 {
	quietly {
		
		use workingdata/cpsidv/monthlydata/cpsb`x', replace
		
		drop statefip0 statefip1

		gen emp2 = emp0 + emp1 // check change in employment status
		
		replace wtfinl0 = 0 if wtfinl0 == .
		replace wtfinl1 = 0 if wtfinl1 == .
		gen weight = (wtfinl0+wtfinl1)/2
		
		drop if ind_names0_n == 0 & emp0 != "N" //given previous command, people s.t. ind19901 == 0 have ind19900 == 0
		
		*EU flows: replace sector in t+1 with sector in t if different
		replace ind_names1_n = ind_names0_n if ind_names0_n != ind_names1_n & emp2 == "EU"
		
		*EN flows: replace sector in t+1 with sector in t if different
		replace ind_names1_n = ind_names0_n if ind_names0_n != ind_names1_n & emp2 == "EN"
		
		*UU flows: replace sector in t+1 with sector in t if different
		replace ind_names1_n = ind_names0_n if ind_names0_n != ind_names1_n & emp2 == "UU"
		
		*UN flows: replace sector in t+1 with sector in t if different
		replace ind_names1_n = ind_names0_n if ind_names0_n != ind_names1_n & emp2 == "UN"
		
		*NU flows: replace sector in t+1 with sector in t if different
		replace ind_names1_n = ind_names0_n if ind_names0_n != ind_names1_n & emp2 == "NU"
		
		*NN flows: replace sector in t+1 with sector in t if different
		replace ind_names1_n = ind_names0_n if ind_names0_n != ind_names1_n & emp2 == "NN"

		save workingdata/cpsidv/temporary_file_1, replace

		levelsof ind_names0_n, local(sectors)

		foreach sec of local sectors {
			
			use workingdata/cpsidv/temporary_file_1, clear
			
			keep if ind_names0_n == `sec'

			sort emp2 ind_names1_n
			egen double flows = sum(weight), by(emp2 ind_names1_n)
			quietly by emp2 ind_names1_n :  gen duplic = cond(_N==1,0,_n)
			drop if duplic > 1

			*rename month month_interview
			*egen month = min(month_interview)
			
			keep emp0 emp1 emp2 ind_names1_n flows year month
			
			save workingdata/cpsidv/temporary_file_2, replace
			
			tempfile total_ total_E total_U total_N EE EU EN UE UU NN NU UN NE 

			** Aggregate flows (From any E U N to any E U N M) **

			use workingdata/cpsidv/temporary_file_2, clear
			
			collapse year month (sum) flows
			rename flows total_flows
			label var total_flows "Total Flows from any E U N in t to any E U N M in t+1"
			save `total_', replace

			** Total E **

			use workingdata/cpsidv/temporary_file_2, clear
			
			keep if emp0=="E" & emp1!="M" // Our base: people for which we know their status in t+1.
			
			count
			if r(N) > 0 {

			collapse year month (sum) flows
			rename flows total_employed
			label var total_employed "Total Employed at time T, given status is available in t+1"
			save `total_E', replace
			
			}
			

			** Total U **

			use workingdata/cpsidv/temporary_file_2, clear
			
			keep if emp0=="U" & emp1!="M"
			
			count
			if r(N) > 0 {
			
			collapse year month (sum) flows
			rename flows total_unemployed
			label var total_unemployed "Total Unemployed at time T, given status is available in t+1"
			save `total_U', replace
			
			}
			
			** Total N **

			use workingdata/cpsidv/temporary_file_2, clear

			keep if emp0=="N" & emp1!="M"
			
			count
			if r(N) > 0 {
			
				collapse year month (sum) flows
				rename flows total_inactive
				label var total_inactive "Total NILF at time T, given status is available in t+1"
				save `total_N', replace
				
			} 
			

			** EMPLOYMENT TO EMPLOYMENT **

			use workingdata/cpsidv/temporary_file_2, clear
			
			keep if emp2=="EE"
			
			count
			if r(N) > 0 {
			
			replace ind_names1_n = 99 if missing(ind_names1_n)

			drop emp1 emp2
			reshape wide flows, i(emp0) j(ind_names1_n)

			drop emp0

			forvalues i=10/11 {
					capture rename flows`i' EE_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' EE_flows`i'
				}
			
			isvar flows99
			local flows99present : word count `r(varlist)' 
				
			if `flows99present'==1 { // Checking if flows99 present; if it is: distributing flows99 to all sectoral flows, according to their relative weights.
				egen total_flows = rowtotal(EE_flows*)
				forvalues i=10/11 {
					capture gen weight_`i' = EE_flows`i' / total_flows
					capture replace EE_flows`i' = EE_flows`i' + (flows99*weight_`i')
				}
				forvalues i=0/9 {
					capture gen weight_`i' = EE_flows`i' / total_flows
					capture replace EE_flows`i' = EE_flows`i' + (flows99*weight_`i')
				}
				drop weight* total_flows flows99
			}
			
			save `EE', replace
			
			}

			** EMPLOYMENT TO UNEMPLOYMENT **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="EU"
				
				count
			    if r(N) > 0 {
				
				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0) j(ind_names1_n)

				drop emp0
				
				forvalues i=10/11 {
					capture rename flows`i' EU_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' EU_flows`i'
				}
				
				isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1 {
					egen total_flows = rowtotal(EU_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = EU_flows`i' / total_flows
						capture replace EU_flows`i' = EU_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = EU_flows`i' / total_flows
						capture replace EU_flows`i' = EU_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
				}
				
				save `EU', replace
			}
			
			}

			** UNEMPLOYMENT TO EMPLOYMENT **

			use workingdata/cpsidv/temporary_file_2, clear
			
			keep if emp2=="UE"
			
			count
			if r(N) > 0 {

			replace ind_names1_n = 99 if missing(ind_names1_n)

			drop emp1 emp2
			reshape wide flows, i(emp0) j(ind_names1_n)
			
			drop emp0

			forvalues i=10/11 {
					capture rename flows`i' UE_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' UE_flows`i'
				}
			
			isvar flows99
			local flows99present : word count `r(varlist)' 
				
			if `flows99present'==1  {
				egen total_flows = rowtotal(UE_flows*)
				forvalues i=0/9 {
					capture gen weight_`i' = UE_flows`i' / total_flows
					capture replace UE_flows`i' = UE_flows`i' + (flows99*weight_`i')
				}
				forvalues i=10/11 {
					capture gen weight_`i' = UE_flows`i' / total_flows
					capture replace UE_flows`i' = UE_flows`i' + (flows99*weight_`i')
				}
				drop weight* total_flows flows99
			}
			
			save `UE', replace
			
			}

			** UNEMPLOYMENT TO UNEMPLOYMENT **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="UU"
				
				count
			    if r(N) > 0 {

				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0) j(ind_names1_n)

				drop emp0

				forvalues i=10/11 {
					capture rename flows`i' UU_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' UU_flows`i'
				}
				
                isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1  { // Checking if flows99 present; if it is: distributing flows99 to all sectoral flows, according to their relative weights.
					egen total_flows = rowtotal(UU_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = UU_flows`i' / total_flows
						capture replace UU_flows`i' = UU_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = UU_flows`i' / total_flows
						capture replace UU_flows`i' = UU_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
				}
			
				save `UU', replace
			}
			
			}
			
			
		    ** UNEMPLOYMENT TO INACTIVES **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="UN"
				
				count
			    if r(N) > 0 {

				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0) j(ind_names1_n)

				drop emp0

				forvalues i=10/11 {
					capture rename flows`i' UN_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' UN_flows`i'
				}
				
                isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1  { // Checking if flows99 present; if it is: distributing flows99 to all sectoral flows, according to their relative weights.
					egen total_flows = rowtotal(UN_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = UN_flows`i' / total_flows
						capture replace UN_flows`i' = UN_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = UN_flows`i' / total_flows
						capture replace UN_flows`i' = UN_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
				}
			
				save `UN', replace
			}
			
			}
			 
			
			*INACTIVES TO INACTIVES **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="NN"
				
				count
			    if r(N) > 0 {

				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0) j(ind_names1_n)

				drop emp0

				forvalues i=10/11 {
					capture rename flows`i' NN_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' NN_flows`i'
				}
				
                isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1  { // Checking if flows99 present; if it is: distributing flows99 to all sectoral flows, according to their relative weights.
					egen total_flows = rowtotal(NN_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = NN_flows`i' / total_flows
						capture replace NN_flows`i' = NN_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = NN_flows`i' / total_flows
						capture replace NN_flows`i' = NN_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
				}
			
				save `NN', replace
			}
			
			}
			
			
		    ** EMPLOYMENT TO INACTIVES **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="EN"
				
				count
			    if r(N) > 0 {

				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0) j(ind_names1_n)

				drop emp0

				forvalues i=10/11 {
					capture rename flows`i' EN_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' EN_flows`i'
				}
				
                isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1  { // Checking if flows99 present; if it is: distributing flows99 to all sectoral flows, according to their relative weights.
					egen total_flows = rowtotal(EN_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = EN_flows`i' / total_flows
						capture replace EN_flows`i' = EN_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = EN_flows`i' / total_flows
						capture replace EN_flows`i' = EN_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
				}
			
				save `EN', replace
			}
			
			}

			/** EMPLOYMENT FLOWS TO NIU **
			
			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="EM" // all flows from e to miss
				
				count
			    if r(N) > 0 {
				
				collapse year month (sum) flows
				rename flows flows_e_to_NIU
				label var flows_e_to_NIU "Flows from E to NIU"

				save `e_to_NIU', replace
			}
			
			}*/

			/*** EMPLOYMENT FLOWS TO INACTIVES **
			
			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="EN" // all flows from e to inactive
				
				count
			    if r(N) > 0 {
				
				collapse year month (sum) flows
				rename flows flows_e_to_inactives
				label var flows_e_to_inactives "Flows from E to NILF"

				save `e_to_inactives', replace
			}
			
			}*/
		
		    /** INACTIVES TO EMPLOYMENT FLOWS **
			
			use workingdata/cpsidv/temporary_file_2, clear
                
            capture {
			
                keep if emp2 == "NE" // all flows from e to inactive
				
				count
			    if r(N) > 0 {
				
                collapse year month (sum) flows
                rename flows flows_inactives_to_e
                label var flows_inactives_to_e "Flows from NILF to e"

                save `inactives_to_e', replace
				
			}
			
			else {
					
				gen flows_inactives_to_e = .
				label var flows_inactives_to_e "Flows from NILF to e"

                save `inactives_to_e', replace
					
				}
			
            }*/
			
			/** INACTIVES TO UNEMPLOYMENT FLOWS **
			
			use workingdata/cpsidv/temporary_file_2, clear
                
            capture {
			
                keep if emp2 == "NU" // all flows from u to inactive
				
				count
			    if r(N) > 0 {
				
                collapse year month (sum) flows
                rename flows flows_inactives_to_u
                label var flows_inactives_to_u "Flows from NILF to u"

                save `inactives_to_u', replace
				
			}
			
			else {
					
				gen flows_inactives_to_u = .
				label var flows_inactives_to_u "Flows from NILF to u"

                save `inactives_to_u', replace
					
				}
			
            }*/
			
			
			*INACTIVES TO UNEMPLOYMENT by sector of destination**

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="NU"
				
				count
			    if r(N) > 0 {

				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0) j(ind_names1_n)

				drop emp0

				forvalues i=10/11 {
					capture rename flows`i' NU_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' NU_flows`i'
				}
				
                isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1  { // Checking if flows99 present; if it is: distributing flows99 to all sectoral flows, according to their relative weights.
					egen total_flows = rowtotal(NU_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = NU_flows`i' / total_flows
						capture replace NU_flows`i' = NU_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = NU_flows`i' / total_flows
						capture replace NU_flows`i' = NU_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
				}
			
				save `NU', replace
			}
			
			}
			
			
			** INACTIVES TO EMPLOYMENT by sector of destination **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
			
				keep if emp2=="NE"
				
				count
				if r(N) > 0 {
				
				replace ind_names1_n = 99 if missing(ind_names1_n)

				drop emp1 emp2
				reshape wide flows, i(emp0) j(ind_names1_n)

				drop emp0
				
				forvalues i=10/11 {
					capture rename flows`i' NE_flows`i'
				}
				
				forvalues i=0/9 {
					capture rename flows`i' NE_flows`i'
				}
				
				isvar flows99
				local flows99present : word count `r(varlist)' 
				
				if `flows99present'==1 {
					egen total_flows = rowtotal(NE_flows*)
					forvalues i=10/11 {
						capture gen weight_`i' = NE_flows`i' / total_flows
						capture replace NE_flows`i' = NE_flows`i' + (flows99*weight_`i')
					}
					forvalues i=0/9 {
						capture gen weight_`i' = NE_flows`i' / total_flows
						capture replace NE_flows`i' = NE_flows`i' + (flows99*weight_`i')
					}
					drop weight* total_flows flows99
					
				}
				
				save `NE', replace
				
				}
				
				else {
				
				  forvalues i = 10/11 {
				     gen NE_flows`i' = .
				    }
				  
				  forvalues i = 0/9 {
				     gen NE_flows`i' = .
				    }
				  
				  save `NE', replace 
				
				 }
			
			}
			
			/** UNEMPLOYMENT FLOWS TO NIU **
			
			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="UM" // all flows from U to miss
				
				count
			    if r(N) > 0 {
				
				collapse year month (sum) flows
				rename flows flows_u_to_NIU
				label var flows_u_to_NIU "Flows from U to NIU"

				save `u_to_NIU', replace
			} 
			
			else {
					
				gen flows_u_to_NIU = .
				label var flows_u_to_NIU "Flows from U to NIU"

                save `u_to_NIU', replace
					
				}
			
			}*/

			/** UNEMPLOYMENT FLOWS TO INACTIVES **
			
			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="UN" // all flows from u to inactives
				
				count
			    if r(N) > 0 {
				
				collapse year month (sum) flows
				rename flows flows_u_to_inactives
				label var flows_u_to_inactives "Flows from U to NILF"

				save `u_to_inactives'', replace
			}
			
			else {
					
				gen flows_u_to_inactives = .
				label var flows_u_to_inactives "Flows from U to NILF"

                save `u_to_inactives', replace
					
				}
			
			
			
			}*/
			
			/** ALL FLOWS TO NIU **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture{
				keep if emp2=="EM"| emp2=="UM" | emp2 =="NM" // all flows to miss
				
				count
			    if r(N) > 0 {
				
				collapse year month (sum) flows
				rename flows flows_to_NIU
				label var flows_to_NIU "Flows from E/U/N to NIU"

				save `NIU', replace
			}
			
			}*/

			/** ALL FLOWS TO INACTIVES **

			use workingdata/cpsidv/temporary_file_2, clear
			
			capture {
				keep if emp2=="EN"| emp2=="UN" | emp2 =="NN" // all flows to inactives
				
				count
			    if r(N) > 0 {
				
				collapse year month (sum) flows
				rename flows flows_to_inactive
				label var flows_to_inactive "Flows from E/U/N to Inactive"

				save `inactive', replace
			}
			
			}*/

			capture merge 1:1 year month using `UE', nogen
			capture merge 1:1 year month using `EU', nogen
			capture merge 1:1 year month using `EE', nogen
			capture merge 1:1 year month using `UU', nogen
			*capture merge 1:1 year month using `e_to_NIU', nogen
			*capture merge 1:1 year month using `u_to_NIU', nogen
			*capture merge 1:1 year month using `e_to_inactives', nogen
			*capture merge 1:1 year month using `u_to_inactives', nogen
			*capture merge 1:1 year month using `NIU', nogen
			*capture merge 1:1 year month using `inactive', nogen
			capture merge 1:1 year month using `total_', nogen
			capture merge 1:1 year month using `total_E', nogen
			capture merge 1:1 year month using `total_U', nogen
			*capture merge 1:1 year month using `inactives_to_e', nogen
			*capture merge 1:1 year month using `inactives_to_u', nogen
			capture merge 1:1 year month using `NE', nogen
			capture merge 1:1 year month using `total_N', nogen
			capture merge 1:1 year month using `NN', nogen
			capture merge 1:1 year month using `NU', nogen
			capture merge 1:1 year month using `UN', nogen
			capture merge 1:1 year month using `EN', nogen
			
			if `x' == `first' {
				save workingdata/cpsidv/flows_`sec'_national, replace
			}
			else {
				append using workingdata/cpsidv/flows_`sec'_national
				save workingdata/cpsidv/flows_`sec'_national, replace
			}
		}
		
		local x = `x' + 1
		if (`x'-13)/100 == int((`x'-13)/100) {
			local x = `x' + 88
			noisily display (`x'-1)/100
			}
		}
	else {
		local x = `x' + 1
		if (`x'-13)/100 == int((`x'-13)/100) {
			local x = `x' + 88
			noisily display (`x'-1)/100
			}
	}
}


*All Flows Combined
forvalues x= 0/11 { 
	
	use workingdata/cpsidv/flows_`x'_national, clear
	capture drop ind_names1_n emp0 emp1 emp2 flows
	gen previous_sector = `x'
	
	capture order previous_sector EE* EU* EN* UU* UE* UN* NN* NE* NU* total_employed total_unemployed total_inactive
	
	if `x' == 0 {
			save final_data/cpsidv/all_flows_national, replace
		}
		else {
			append using final_data/cpsidv/all_flows_national
			save final_data/cpsidv/all_flows_national, replace
		}
	
}

order year month previous_sector EE* EU* EN* UU* UE* UN* NN* NU* NE*
gen date = year*100 + month
order date year month
save final_data/cpsidv/all_flows_national, replace

use final_data/cpsidv/all_flows_national, clear


xtset previous_sector date
tsfill 
keep if year >= 1995

save final_data/cpsidv/all_flows_national, replace

********************************************************************************



