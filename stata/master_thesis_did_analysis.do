/*==============================================================================

    MASTER THESIS DO-FILE

    "Undocumented Workers and Monopsony:
     Evidence from the 2001-2021 ISMU Survey"

    Jacopo Ghigo · Bocconi University · Supervisor: Prof. Tito Boeri

    This file unifies descriptive analysis and the 2009 amnesty DiD
    analysis into a single reproducible pipeline.

    DATA:   $data\ISMU_2001_2021.dta  (ISMU survey, 2001-2021)
    PERIOD: 2004-2013 (centred on the 2009 domestic-sector amnesty)

    OUTPUTS

    MAIN TEXT
      tables/tab1_wage_by_status.tex          Table 1  — Mean monthly wages by legal status
      tables/tab2_wage_gap.tex                Table 2  — OLS wage-gap regressions
      tables/main_results.tex                 Table 3  — Main DiD results
      images/fig1_wage_timeseries.pdf/png     Figure 2 — Wage evolution by legal status
      images/pretrends_raw.pdf/png            Figure 3 — Pre-trends (raw)
      images/event_study.pdf/png              Figure 4 — Event study
      images/share_irregular_by_sector.pdf/png Figure 1 — Share irregular by sector

    APPENDIX
      tables/tabA1_sample_size.tex            Table 4  — Sample size by year x status
      tables/tabA2_composition.tex            Table 5  — Summary statistics by status
      tables/tabA3_wage_detailed.tex          Table 6  — Earnings by sector
      tables/balance_table.tex                Table 7  — Covariate balance
      tables/first_stage.tex                  Table 8  — First stage
      tables/placebo_tests.tex                Table 9  — Placebo tests
      tables/threshold_sensitivity.tex        Table 10 — Threshold sensitivity
      tables/heterogeneity.tex                Table 11 — Heterogeneity
      tables/monopsony_test.tex               Table 12 — Monopsony test
      tables/borjas_edo_spillover.tex         Table 13 — Borjas-Edo spillover test
      images/monopsony_dispersion.pdf/png     Figure 5 — Residual dispersion by sector
      images/figA4_earnings_distribution.pdf/png Figure 7 — Earnings distribution
      images/p_irreg_histogram.pdf/png        Figure 8 — P(Undocumented) distribution
      images/common_support.pdf/png           Figure 9 — Common support
      images/pretrends_residualized.pdf/png   Figure 10 — Pre-trends (residualized)

==============================================================================*/


* --- Part 0: Setup ---

clear all
set more off
set linesize 255
capture log close

* Paths
if "`c(username)'" == "YOUR_USERNAME" {
    global data    "/path/to/data"
    global thesis  "/path/to/thesis"
}

* Collaborator path -- edit as needed
if "`c(username)'" == "COLLABORATOR" {
    global data    "/path/to/data"
    global thesis  "/path/to/thesis"
}

global tables  "$thesis\tables"
global images  "$thesis\images"

cap mkdir "$tables"
cap mkdir "$images"

* Log
log using "$thesis\master_thesis.log", replace

* Graph scheme
set scheme s2color
graph set window fontface "Times New Roman"

* Colour palette -- descriptive figures (colorblind-friendly)
global col_cit   "165 28 48"        // dark crimson (matches citeblue)
global col_reg   "31 119 180"       // steel blue
global col_irr   "44 160 44"        // green

* Line patterns
global lp_cit    "solid"
global lp_reg    "dash"
global lp_irr    "shortdash_dot"

* Marker symbols
global mk_cit    "O"
global mk_reg    "D"
global mk_irr    "T"

* Common graph options
global gopt      "graphregion(color(white)) plotregion(color(white))"
global fmt_y     "ylabel(, angle(0) format(%9.0f) labsize(small) nogrid)"
global fmt_x     "xlabel(2004(1)2013, labsize(small))"


* --- Part 1: Data Preparation ---

use "$data\ISMU_2001_2021.dta", clear

* Drop 2001 wave (different methodology / incomplete coverage)
drop if year == 2001

* Keep positive wages
keep if !missing(wage) & wage > 0

* Trim at 1st and 99th percentiles
quietly summarize wage, detail
drop if wage < r(p1) | wage > r(p99)

* Drop missing legal status
drop if ps_simple == .

* Restrict to DiD estimation period (2009 amnesty)
keep if inrange(year, 2004, 2013)

* Renames
rename gender   female
rename country  nationality
rename provincia province

* Derived variables
gen earnings = wage
gen lnwage   = ln(wage)
gen age2     = age * age
gen age_sq   = age^2  / 100
gen ysm_sq   = ysm^2  / 100

label variable earnings  "Monthly earnings (EUR)"
label variable lnwage    "Log monthly earnings"
label variable age2      "Age squared"
label variable age_sq    "Age-squared / 100"
label variable ysm_sq    "YSM-squared / 100"

* Reclassify: "waiting for regularization" (ps == 4) as irregular
replace ps_simple = 3 if ps == 4

* Treatment / control indicators
gen domestic   = inlist(occupation, 13, 14, 15, 16)
gen irregular  = (ps_simple == 3)
gen regular    = (ps_simple == 1 | ps_simple == 2)
gen pre2009    = (year <= 2009)
gen post       = (year >= 2010)

label variable domestic   "Domestic worker (occ 13-16)"
label variable irregular  "Undocumented status (no permit or awaiting regularization)"
label variable regular    "Documented status (has permit)"
label variable pre2009    "Pre-amnesty (year <= 2009)"
label variable post       "Post-amnesty (year >= 2010)"

* Sector groupings (for descriptive Table A3)
gen sector = .
replace sector = 1 if inlist(occupation, 13, 14, 15, 16, 17)
replace sector = 2 if inlist(occupation, 1, 3, 4, 11)
replace sector = 3 if inlist(occupation, 2, 6, 7, 8, 9, 10, 12)
replace sector = 4 if occupation == 5
replace sector = 5 if inlist(occupation, 18, 19, 20, 21, 22)

label define sector_lbl 1 "Domestic/care" 2 "Manufacturing/construction" ///
                        3 "Services/retail" 4 "Agriculture" 5 "Other"
label values sector sector_lbl

* Labels
capture label drop ps_lbl
label define ps_lbl  1 "Citizen" 2 "Documented" 3 "Undocumented"
label values ps_simple ps_lbl

capture label drop fem_lbl
label define fem_lbl 0 "Male" 1 "Female"
label values female fem_lbl

capture label drop edu_lbl
label define edu_lbl 1 "No degree" 2 "Compulsory" 3 "Secondary" 4 "University"
label values education edu_lbl

capture label drop age_lbl
label define age_lbl 1 "21-29" 2 "30-44" 3 "45-59" 4 "60+"
label values age_cat age_lbl

capture label drop ysm_lbl
label define ysm_lbl 1 "0-2" 2 "3-10" 3 "11-20" 4 "21+"
label values ysm_cat ysm_lbl

* Save full cleaned sample (for reload in later preserve/restore blocks)
tempfile fullsample
save `fullsample'

display "Part 1 complete: " _N " observations in full cleaned sample (2004-2013)."



* ===== MAIN TEXT =====


* --- Part 2: Table 1 -- Mean Monthly Wages by Legal Status ---

/*  Panel table with Overall, Gender, Education, Age, and Years Since Migration.
    Columns: Citizen | Documented | Undocumented.
    Bottom rows: raw percentage gaps (Undocumented relative to Documented / Citizen).
*/

*  Overall statistics
foreach s in 1 2 3 {
    quietly summarize earnings if ps_simple == `s'
    local omean_`s' : display %9.0f r(mean)
    local osd_`s'   : display %9.0f r(sd)
    local on_`s'    : display %12.0fc r(N)
    local omean_`s' = strtrim("`omean_`s''")
    local osd_`s'   = strtrim("`osd_`s''")
    local on_`s'    = strtrim("`on_`s''")

    if `s' == 1  local M1 = r(mean)
    if `s' == 2  local M2 = r(mean)
    if `s' == 3  local M3 = r(mean)
}

* Raw percentage gaps
local gap_reg : display %4.1f ((`M3' - `M2') / `M2') * 100
local gap_cit : display %4.1f ((`M3' - `M1') / `M1') * 100
local gap_reg = strtrim("`gap_reg'")
local gap_cit = strtrim("`gap_cit'")

*  Cell means: Gender
foreach s in 1 2 3 {
    foreach g in 0 1 {
        quietly summarize earnings if ps_simple == `s' & female == `g'
        local g`g'_`s' : display %9.0f r(mean)
        local g`g'_`s' = strtrim("`g`g'_`s''")
    }
}

*  Cell means: Education
foreach s in 1 2 3 {
    forvalues e = 1/4 {
        capture quietly summarize earnings if ps_simple == `s' & education == `e'
        if _rc == 0 & r(N) > 0 {
            local e`e'_`s' : display %9.0f r(mean)
        }
        else {
            local e`e'_`s' "---"
        }
        local e`e'_`s' = strtrim("`e`e'_`s''")
    }
}

*  Cell means: Age
foreach s in 1 2 3 {
    forvalues a = 1/4 {
        capture quietly summarize earnings if ps_simple == `s' & age_cat == `a'
        if _rc == 0 & r(N) > 0 {
            local a`a'_`s' : display %9.0f r(mean)
        }
        else {
            local a`a'_`s' "---"
        }
        local a`a'_`s' = strtrim("`a`a'_`s''")
    }
}

*  Cell means: Years since migration (first 3 categories)
foreach s in 1 2 3 {
    forvalues y = 1/3 {
        capture quietly summarize earnings if ps_simple == `s' & ysm_cat == `y'
        if _rc == 0 & r(N) > 0 {
            local y`y'_`s' : display %9.0f r(mean)
        }
        else {
            local y`y'_`s' "---"
        }
        local y`y'_`s' = strtrim("`y`y'_`s''")
    }
}

*  Write LaTeX
file open tex using "$tables\tab1_wage_by_status.tex", write replace

file write tex "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}lccc}" _n
file write tex "\hline\hline" _n
file write tex "\\[-6pt]" _n
file write tex " & Citizen & Documented & Undocumented \\[4pt]" _n
file write tex "\hline" _n

* Overall
file write tex "\multicolumn{4}{@{}l}{\textit{Overall}} \\[3pt]" _n
file write tex "\quad Mean earnings"           " & `omean_1' & `omean_2' & `omean_3' \\" _n
file write tex "\quad {\footnotesize (Std.\ Dev.)}" " & {\footnotesize (`osd_1')} & {\footnotesize (`osd_2')} & {\footnotesize (`osd_3')} \\" _n
file write tex "\quad \$N\$"               " & `on_1' & `on_2' & `on_3' \\" _n
file write tex "\hline" _n

* Gender
file write tex "\multicolumn{4}{@{}l}{\textit{Gender}} \\[3pt]" _n
file write tex "\quad Male"    " & `g0_1' & `g0_2' & `g0_3' \\" _n
file write tex "\quad Female"  " & `g1_1' & `g1_2' & `g1_3' \\" _n
file write tex "\hline" _n

* Education
file write tex "\multicolumn{4}{@{}l}{\textit{Education}} \\[3pt]" _n
file write tex "\quad No degree"   " & `e1_1' & `e1_2' & `e1_3' \\" _n
file write tex "\quad Compulsory"  " & `e2_1' & `e2_2' & `e2_3' \\" _n
file write tex "\quad Secondary"   " & `e3_1' & `e3_2' & `e3_3' \\" _n
file write tex "\quad University"  " & `e4_1' & `e4_2' & `e4_3' \\" _n
file write tex "\hline" _n

* Age
file write tex "\multicolumn{4}{@{}l}{\textit{Age}} \\[3pt]" _n
file write tex "\quad 21--29"  " & `a1_1' & `a1_2' & `a1_3' \\" _n
file write tex "\quad 30--44"  " & `a2_1' & `a2_2' & `a2_3' \\" _n
file write tex "\quad 45--59"  " & `a3_1' & `a3_2' & `a3_3' \\" _n
file write tex "\quad 60+"     " & `a4_1' & `a4_2' & `a4_3' \\" _n
file write tex "\hline" _n

* Years since migration
file write tex "\multicolumn{4}{@{}l}{\textit{Years Since Migration}} \\[3pt]" _n
file write tex "\quad 0--2"    " & `y1_1' & `y1_2' & `y1_3' \\" _n
file write tex "\quad 3--10"   " & `y2_1' & `y2_2' & `y2_3' \\" _n
file write tex "\quad 11--20"  " & `y3_1' & `y3_2' & `y3_3' \\" _n

* Raw gaps
file write tex "\hline" _n
file write tex "\multicolumn{4}{@{}l}{\textit{Raw earnings gap (\%)}} \\[3pt]" _n
file write tex "\quad Undocumented vs.\ Documented"  " & & & `gap_reg' \\" _n
file write tex "\quad Undocumented vs.\ Citizen"  " & & & `gap_cit' \\" _n
file write tex "\hline\hline" _n
file write tex "\end{tabular*}" _n

file close tex



* --- Part 3: Figure 1 -- Share of Undocumented Workers by Sector ---

* Reload full dataset -- the analysis sample is already restricted
preserve

use "$data\ISMU_2001_2021.dta", clear
keep if inrange(year, 2004, 2013)

gen domestic = inlist(occupation, 13, 14, 15, 16)
gen irreg = (ps_simple == 3)

collapse (mean) share_irreg=irreg (count) n=irreg, by(year domestic)

gen ci_lo = share_irreg - 1.96 * sqrt(share_irreg * (1 - share_irreg) / n)
gen ci_hi = share_irreg + 1.96 * sqrt(share_irreg * (1 - share_irreg) / n)

twoway (rarea ci_lo ci_hi year if domestic == 1, ///
            fcolor("31 119 180%20") lwidth(none)) ///
       (rarea ci_lo ci_hi year if domestic == 0, ///
            fcolor("165 28 48%20") lwidth(none)) ///
       (connected share_irreg year if domestic == 1, ///
            lcolor("31 119 180") mcolor("31 119 180") ///
            msymbol(circle) msize(medlarge) lwidth(medthick)) ///
       (connected share_irreg year if domestic == 0, ///
            lcolor("165 28 48") mcolor("165 28 48") ///
            msymbol(square) msize(medlarge) lwidth(medthick)), ///
       xline(2009, lpattern(dash) lcolor(gs6) lwidth(thin)) ///
       text(`=0.5' 2009.2 "Amnesty", placement(e) size(small) color(gs6)) ///
       legend(order(3 "Domestic" 4 "Non-domestic") ///
              rows(1) pos(6) region(lcolor(white)) size(small)) ///
       title("Share of Undocumented Workers by Sector", size(medium)) ///
       xtitle("Year", size(small)) ytitle("Share Undocumented", size(small)) ///
       xlabel(2004(1)2013, labsize(small) angle(0)) ///
       ylabel(0(0.2)0.6, labsize(small) grid glcolor(gs14) glpattern(dot) format(%3.1f)) ///
       graphregion(color(white) margin(small)) ///
       plotregion(lcolor(white))
graph export "$images/share_irregular_by_sector.png", replace width(2400)
graph export "$images/share_irregular_by_sector.pdf", replace

restore



* --- Part 4: Figure 2 -- Wage Evolution by Legal Status, 2004-2013 ---





/* --- Exploratory graphs by permit type (not exported, commented out) ---
   These graphs had syntax errors (missing comma before legend options,
   missing closing parenthesis in ps==1 block). Since they are not exported,
   they are skipped to allow the full pipeline to run.

preserve
collapse (mean) earnings, by(year ps domestic)
keep if ps == 0
...
restore
--- end of commented-out exploratory graphs --- */


preserve
    collapse (mean) earnings, by(year ps_simple)

    twoway ///
        (connected earnings year if ps_simple == 1, ///
            color("$col_cit") lpattern($lp_cit) msymbol($mk_cit) ///
            msize(medsmall) lwidth(medthick)) ///
        (connected earnings year if ps_simple == 2, ///
            color("$col_reg") lpattern($lp_reg) msymbol($mk_reg) ///
            msize(medsmall) lwidth(medthick)) ///
        (connected earnings year if ps_simple == 3, ///
            color("$col_irr") lpattern($lp_irr) msymbol($mk_irr) ///
            msize(medsmall) lwidth(medthick)), ///
        legend(order(1 "Citizen" 2 "Documented" 3 "Undocumented") ///
            rows(1) position(6) size(small)) ///
        ytitle("Mean monthly earnings ({&euro})", size(small)) ///
        xtitle("") ///
        $fmt_y $fmt_x $gopt

    graph export "$images\fig1_wage_timeseries.pdf", replace
    graph export "$images\fig1_wage_timeseries.png", replace width(2400)
restore



* --- Part 5: Table 2 -- Wage Gap OLS Regressions ---

/*  Dependent variable: log monthly earnings (lnwage).
    Reference category for ps_simple: 1 = Citizen.
    Coefficients on 2.ps_simple (Documented) and 3.ps_simple (Undocumented)
    estimate the conditional log-earnings gap relative to citizens.

    (1)  Status + age + female + year FE + province FE + origin FE
    (2)  + age-squared/100 + YSM + YSM-squared/100 + part-time + education FE
    (3)  + labour-market-status FE + occupation FE   [preferred]
*/

eststo clear

eststo m1: reg lnwage i.ps_simple age female ///
               i.year i.province i.area_wb, robust

eststo m2: reg lnwage i.ps_simple age age_sq female ysm ysm_sq part_time ///
               i.year i.province i.area_wb i.education, robust

eststo m3: reg lnwage i.ps_simple age age_sq female ysm ysm_sq part_time ///
               i.year i.province i.area_wb i.education i.labmkt i.occupation, robust

* Export clean LaTeX table -- only key coefficients, FE in note
esttab m1 m2 m3 using "$tables/tab2_wage_gap.tex", replace ///
    keep(2.ps_simple 3.ps_simple) ///
    se star(* 0.10 ** 0.05 *** 0.01) label noconstant nodepvars ///
    b(%8.3f) se(%8.3f) ///
    nomtitles nonumbers collabels(none) ///
    coeflabels(2.ps_simple "Documented" 3.ps_simple "Undocumented") ///
    stats(N r2, fmt(%12.0fc %6.3f) labels("Observations" "R-squared")) ///
    prehead("\begin{table}[htbp]\centering" ///
            "\def\sym#1{\ifmmode^{#1}\else\(^{#1}\)\fi}" ///
            "\caption{OLS estimates: log monthly wages\label{tab:wagegap}}" ///
            "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}l*{3}{c}}" ///
            "\hline\hline" ///
            "\\[-6pt]") ///
    posthead("&\multicolumn{1}{c}{(1)}&\multicolumn{1}{c}{(2)}&\multicolumn{1}{c}{(3)}\\[2pt]" ///
             "&\multicolumn{1}{c}{Log Wage}&\multicolumn{1}{c}{Log Wage}&\multicolumn{1}{c}{Log Wage}\\[4pt]" ///
             "\hline") ///
    postfoot("\hline\hline" ///
             "\end{tabular*}" ///
             "\medskip" ///
             "\parbox{\textwidth}{\footnotesize\textit{Notes:} Dependent variable: log monthly wage. Robust standard errors in parentheses. All specifications include year, province, and origin fixed effects. Column~(2) adds education FE and individual controls (age-squared, years since migration, YSM-squared, part-time). Column~(3) adds labour-market-status and occupation FE. \sym{*}~\(p<0.10\), \sym{**}~\(p<0.05\), \sym{***}~\(p<0.01\).}" ///
             "\end{table}") ///
    nonotes

eststo clear



* --- Part 6: Analysis Pipeline ---

* Reload raw data
* P(Undocumented) must be estimated on the FULL dataset (all years, all ps_simple
* values) to match the original analysis pipeline.  The descriptive outputs
* (Parts 2-5) have already been written to disk, so we can safely discard the
* descriptive sample and start fresh.

use "$data\ISMU_2001_2021.dta", clear

* Variable creation (matching original analysis pipeline)
rename country nationality
rename provincia province

gen female = (gender == 1)
gen age2 = age * age
gen lnwage = ln(wage)

label var female "Female"
label var age2 "Age squared"
label var lnwage "Log monthly net income"

* Wage cleaning (on FULL dataset -- NOT restricted to 2004-2013)
drop if wage <= 0 | wage == .
quietly summarize wage, detail
drop if wage < r(p1) | wage > r(p99)

* Reclassify: "waiting for regularization" (ps == 4) as irregular
replace ps_simple = 3 if ps == 4

* Treatment / control indicators
gen domestic = inlist(occupation, 13, 14, 15, 16)
gen irregular = (ps_simple == 3)
gen regular   = (ps_simple == 1 | ps_simple == 2)
gen pre2009   = (year <= 2009)
gen post      = (year >= 2010)

label var domestic  "Domestic worker (occupations 13-16)"
label var irregular "Undocumented status (no permit or awaiting regularization)"
label var regular   "Documented status (has permit)"
label var pre2009   "Pre-amnesty (year <= 2009)"
label var post      "Post-amnesty (year >= 2010)"

tab domestic, missing
tab ps_simple, missing


* 6a. Predict P(Undocumented) from pre-2009 data

* Region from province (10 groups)
egen region = cut(province), group(10)
replace region = region + 1
replace region = 10 if region == . | region == 0
label var region "Region"

* Macro-nationality (6 meaningful geographic regions)
gen origin_macro = .

capture confirm string variable nationality
if _rc == 0 {
    * String variable - use directly

    * 1. North Africa
    replace origin_macro = 1 if inlist(nationality, "marocco", "egitto", "tunisia", "algeria", "libia")

    * 2. Sub-Saharan Africa
    replace origin_macro = 2 if inlist(nationality, "senegal", "ghana", "nigeria", "camerun", "costa d'avorio", "burkina faso", "eritrea", "togo")
    replace origin_macro = 2 if inlist(nationality, "somalia", "benin", "mali", "gambia", "etiopia", "congo", "congo, rep.dem (zaire)", "kenia")
    replace origin_macro = 2 if inlist(nationality, "sudan", "sierra leone", "niger", "guinea", "angola", "capo verde", "mauritania", "liberia")
    replace origin_macro = 2 if inlist(nationality, "guinea bissau", "gabon", "ruanda", "uganda", "burundi", "tanzania", "ciad", "mozambico")
    replace origin_macro = 2 if inlist(nationality, "rep.centrafricana", "zambia", "madagascar", "seychelle", "gibuti", "guinea equatoriale")
    replace origin_macro = 2 if inlist(nationality, "zimbabwe (rhodesia)", "comore", "namibia", "malawi", "botswana", "sao tome' e principe", "lesotho", "swaziland", "mauritio")

    * 3. Eastern Europe (EU + non-EU Balkans/FSU)
    replace origin_macro = 3 if inlist(nationality, "romania", "albania", "ucraina", "moldavia", "russia", "bulgaria", "polonia")
    replace origin_macro = 3 if inlist(nationality, "jugoslavia (serbia-mont.)", "macedonia", "bosnia-erzegovina", "croazia", "ungheria", "bielorussia")
    replace origin_macro = 3 if inlist(nationality, "rep ceca", "slovenia", "slovacchia", "lettonia", "lituania", "estonia", "georgia")
    replace origin_macro = 3 if inlist(nationality, "azerbaigian", "kazakistan", "uzbekistan", "armenia", "tagikistan", "kirghizistan", "turkmenistan", "mongolia")

    * 4. South/Southeast Asia & East Asia
    replace origin_macro = 4 if inlist(nationality, "cina", "india", "pakistan", "bangladesh", "sri lanka (ceylon)", "filippine", "thailandia")
    replace origin_macro = 4 if inlist(nationality, "vietnam", "cambogia", "indonesia", "malaysia", "nepal", "myanmar (birmania)", "laos")
    replace origin_macro = 4 if inlist(nationality, "corea nord", "maldive", "buthan", "brunei")

    * 5. Latin America & Caribbean
    replace origin_macro = 5 if inlist(nationality, "peru'", "equador", "brasile", "bolivia", "colombia", "rep.dominicana", "argentina", "cuba")
    replace origin_macro = 5 if inlist(nationality, "el salvador", "venezuela", "cile", "messico", "uruguay", "dominica", "honduras", "paraguay")
    replace origin_macro = 5 if inlist(nationality, "haiti", "giamaica", "costarica", "guatemala", "nicaragua", "panama", "belize", "bahama")
    replace origin_macro = 5 if inlist(nationality, "saint-lucia", "barbados", "trinidad e tobago", "antigua e barbuda", "saint vincent e grenadine", "guyana", "suriname")

    * 6. Middle East & Other
    replace origin_macro = 6 if inlist(nationality, "turchia", "libano", "siria", "iran", "giordania", "palestina", "iraq", "yemen")
    replace origin_macro = 6 if inlist(nationality, "arabia saudita", "em.arabi uniti", "qatar", "bahrein", "oman", "kuwait", "afghanistan")
    replace origin_macro = 6 if inlist(nationality, "andorra", "apolide", "non risponde")
}
else {
    * Numeric variable - decode first
    decode nationality, gen(nationality_str)

    * 1. North Africa
    replace origin_macro = 1 if inlist(nationality_str, "marocco", "egitto", "tunisia", "algeria", "libia")

    * 2. Sub-Saharan Africa
    replace origin_macro = 2 if inlist(nationality_str, "senegal", "ghana", "nigeria", "camerun", "costa d'avorio", "burkina faso", "eritrea", "togo")
    replace origin_macro = 2 if inlist(nationality_str, "somalia", "benin", "mali", "gambia", "etiopia", "congo", "congo, rep.dem (zaire)", "kenia")
    replace origin_macro = 2 if inlist(nationality_str, "sudan", "sierra leone", "niger", "guinea", "angola", "capo verde", "mauritania", "liberia")
    replace origin_macro = 2 if inlist(nationality_str, "guinea bissau", "gabon", "ruanda", "uganda", "burundi", "tanzania", "ciad", "mozambico")
    replace origin_macro = 2 if inlist(nationality_str, "rep.centrafricana", "zambia", "madagascar", "seychelle", "gibuti", "guinea equatoriale")
    replace origin_macro = 2 if inlist(nationality_str, "zimbabwe (rhodesia)", "comore", "namibia", "malawi", "botswana", "sao tome' e principe", "lesotho", "swaziland", "mauritio")

    * 3. Eastern Europe (EU + non-EU Balkans/FSU)
    replace origin_macro = 3 if inlist(nationality_str, "romania", "albania", "ucraina", "moldavia", "russia", "bulgaria", "polonia")
    replace origin_macro = 3 if inlist(nationality_str, "jugoslavia (serbia-mont.)", "macedonia", "bosnia-erzegovina", "croazia", "ungheria", "bielorussia")
    replace origin_macro = 3 if inlist(nationality_str, "rep ceca", "slovenia", "slovacchia", "lettonia", "lituania", "estonia", "georgia")
    replace origin_macro = 3 if inlist(nationality_str, "azerbaigian", "kazakistan", "uzbekistan", "armenia", "tagikistan", "kirghizistan", "turkmenistan", "mongolia")

    * 4. South/Southeast Asia & East Asia
    replace origin_macro = 4 if inlist(nationality_str, "cina", "india", "pakistan", "bangladesh", "sri lanka (ceylon)", "filippine", "thailandia")
    replace origin_macro = 4 if inlist(nationality_str, "vietnam", "cambogia", "indonesia", "malaysia", "nepal", "myanmar (birmania)", "laos")
    replace origin_macro = 4 if inlist(nationality_str, "corea nord", "maldive", "buthan", "brunei")

    * 5. Latin America & Caribbean
    replace origin_macro = 5 if inlist(nationality_str, "peru'", "equador", "brasile", "bolivia", "colombia", "rep.dominicana", "argentina", "cuba")
    replace origin_macro = 5 if inlist(nationality_str, "el salvador", "venezuela", "cile", "messico", "uruguay", "dominica", "honduras", "paraguay")
    replace origin_macro = 5 if inlist(nationality_str, "haiti", "giamaica", "costarica", "guatemala", "nicaragua", "panama", "belize", "bahama")
    replace origin_macro = 5 if inlist(nationality_str, "saint-lucia", "barbados", "trinidad e tobago", "antigua e barbuda", "saint vincent e grenadine", "guyana", "suriname")

    * 6. Middle East & Other
    replace origin_macro = 6 if inlist(nationality_str, "turchia", "libano", "siria", "iran", "giordania", "palestina", "iraq", "yemen")
    replace origin_macro = 6 if inlist(nationality_str, "arabia saudita", "em.arabi uniti", "qatar", "bahrein", "oman", "kuwait", "afghanistan")
    replace origin_macro = 6 if inlist(nationality_str, "andorra", "apolide", "non risponde")

    drop nationality_str
}

* Catch remaining (missing, etc.)
replace origin_macro = 6 if origin_macro == .

label var origin_macro "Origin macro-region"
label define origin_macro_lbl 1 "North Africa" 2 "Sub-Saharan Africa" 3 "Eastern Europe" ///
    4 "Asia" 5 "Latin America" 6 "Middle East/Other"
label values origin_macro origin_macro_lbl

* Analysis-specific age categories (overwrite descriptive labels)
cap drop age_cat
gen age_cat = 1 if age < 25
replace age_cat = 2 if age >= 25 & age < 35
replace age_cat = 3 if age >= 35 & age < 45
replace age_cat = 4 if age >= 45 & age < 55
replace age_cat = 5 if age >= 55
label var age_cat "Age category"

* Education categories (analysis)
gen educ_cat = 1 if education <= 2
replace educ_cat = 2 if education == 3
replace educ_cat = 3 if education >= 4
replace educ_cat = . if education == .
label var educ_cat "Education category"

* YSM categories (analysis)
cap drop ysm_cat
gen ysm_cat = 1 if ysm < 3
replace ysm_cat = 2 if ysm >= 3 & ysm < 7
replace ysm_cat = 3 if ysm >= 7 & ysm < 12
replace ysm_cat = 4 if ysm >= 12
replace ysm_cat = . if ysm == .
label var ysm_cat "YSM category"

* Estimate P(Undocumented | X) using ALL pre-2009 workers
display "Estimating P(Undocumented | X) on pre-2009 sample..."
logit irregular i.female i.age_cat i.educ_cat i.ysm_cat i.origin_macro i.region ///
    i.year if pre2009 == 1, iterate(100)

* Predict for ALL observations (all years)
predict p_irreg, pr
label var p_irreg "Predicted P(Undocumented) - from pre-2009 model"

summarize p_irreg, detail


* 6b. Define high P(irregular) threshold

* Multiple thresholds for robustness
egen p_irreg_p75 = pctile(p_irreg), p(75)
egen p_irreg_p66 = pctile(p_irreg), p(66.67)
egen p_irreg_p50 = pctile(p_irreg), p(50)

gen high_p_irreg          = (p_irreg >= p_irreg_p75)
gen high_p_irreg_tercile  = (p_irreg >= p_irreg_p66)
gen high_p_irreg_median   = (p_irreg >= p_irreg_p50)

label var high_p_irreg         "High P(Undocumented) - top quartile"
label var high_p_irreg_tercile "High P(Undocumented) - top tercile"
label var high_p_irreg_median  "High P(Undocumented) - above median"

* Save full sample with analysis variables (for threshold sensitivity etc.)
tempfile fullsample_analysis
save `fullsample_analysis'


* 6c. Construct analysis sample

* Mark observations to include in analysis
gen in_sample = 0

* PRE-2009: Include IRREGULAR workers only (both domestic and non-domestic)
replace in_sample = 1 if pre2009 == 1 & irregular == 1

* POST-2009 TREATMENT: Documented domestic workers with high P(irregular)
replace in_sample = 1 if post == 1 & domestic == 1 & regular == 1 & high_p_irreg == 1

* POST-2009 CONTROL: Undocumented non-domestic workers
replace in_sample = 1 if post == 1 & domestic == 0 & irregular == 1

label var in_sample "Included in analysis sample"

tab domestic if pre2009 == 1 & irregular == 1

count if post == 1 & domestic == 1 & regular == 1 & high_p_irreg == 1
count if post == 1 & domestic == 0 & irregular == 1

* Restrict to analysis sample
keep if in_sample == 1

* Restrict to analysis window (2004-2013)
keep if inrange(year, 2004, 2013)

* Drop observations with missing covariates
drop if age == . | female == . | ysm == . | education == .

tab year domestic


* 6d. Stuart et al. (2014) propensity score weights

* Create 4 groups (treatment x time)
gen group = .
replace group = 1 if domestic == 1 & post == 0  // Domestic, Pre (TARGET)
replace group = 2 if domestic == 1 & post == 1  // Domestic, Post
replace group = 3 if domestic == 0 & post == 0  // Non-domestic, Pre
replace group = 4 if domestic == 0 & post == 1  // Non-domestic, Post

label define group_lbl 1 "Domestic, Pre (Target)" 2 "Domestic, Post" ///
                       3 "Non-domestic, Pre" 4 "Non-domestic, Post"
label values group group_lbl

tab group, missing

* Estimate P(Domestic | X) and P(Post | X) separately
quietly logit domestic i.female i.age_cat i.educ_cat i.ysm_cat i.origin_macro i.region, iterate(100)
predict p_domestic, pr

quietly logit post i.female i.age_cat i.educ_cat i.ysm_cat i.origin_macro i.region, iterate(100)
predict p_post, pr

* Construct group probabilities (under conditional independence)
gen phat1 = p_domestic * (1 - p_post)           // Domestic, Pre [TARGET]
gen phat2 = p_domestic * p_post                  // Domestic, Post
gen phat3 = (1 - p_domestic) * (1 - p_post)     // Non-domestic, Pre
gen phat4 = (1 - p_domestic) * p_post            // Non-domestic, Post

* Calculate Stuart et al. weights: w = phat1 / phat_g
gen weight = .
replace weight = phat1 / phat1 if group == 1  // = 1
replace weight = phat1 / phat2 if group == 2
replace weight = phat1 / phat3 if group == 3
replace weight = phat1 / phat4 if group == 4

label var weight "Stuart et al. propensity score weight"

* Create capped weights (to handle extreme values)
gen weight_cap10 = min(weight, 10)
gen weight_cap5  = min(weight, 5)
gen weight_cap3  = min(weight, 3)

label var weight_cap5 "Weights capped at 5"

tabstat weight weight_cap5, by(group) stats(n mean sd min p50 max)



* --- Part 7: Table 3 -- Main DiD Results ---

* Create interaction term
gen domestic_post = domestic * post
label var domestic_post "Domestic x Post"

* Model 1: Unweighted, no controls
reghdfe lnwage domestic_post domestic post, ///
    absorb(year province) cluster(comune)
estimates store m1_basic

* Model 2: Unweighted, with controls
reghdfe lnwage domestic_post domestic post ///
    i.female age age2 i.education ysm, ///
    absorb(year province) cluster(comune)
estimates store m2_controls

* Model 3: Weighted (cap 5), with controls - MAIN SPECIFICATION
reghdfe lnwage domestic_post domestic post ///
    i.female age age2 i.education ysm ///
    [aweight=weight_cap5], ///
    absorb(year province) cluster(comune)
estimates store m3_weighted

* Model 4: With nationality controls
reghdfe lnwage domestic_post domestic post ///
    i.female age age2 i.education ysm i.origin_macro ///
    [aweight=weight_cap5], ///
    absorb(year province) cluster(province)
estimates store m4_nationality

estimates table m1_basic m2_controls m3_weighted, ///
    keep(domestic_post) b se

* Export main results table (3 columns: basic, controls, weighted)
local dollar = char(36)
esttab m1_basic m2_controls m3_weighted ///
    using "$tables/main_results.tex", replace ///
    label se star(* 0.10 ** 0.05 *** 0.01) ///
    keep(domestic_post) ///
    coeflabels(domestic_post "Domestic `dollar'\times`dollar' Post") ///
    stats(N r2, fmt(%9.0fc 3) labels("Observations" "\(R^2\)")) ///
    prehead("\begin{table}[htbp]\centering" ///
            "\def\sym#1{\ifmmode^{#1}\else\(^{#1}\)\fi}" ///
            "\caption{Effect of 2009 Amnesty on Wages: Domestic vs Non-Domestic Workers}\label{tab:mainresults}" ///
            "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}l*{3}{c}}" ///
            "\hline\hline" ///
            "\\[-6pt]") ///
    postfoot("\hline\hline" ///
             "\end{tabular*}" ///
             "\medskip" ///
             "\parbox{\textwidth}{\footnotesize\textit{Notes:} Dependent variable: log monthly wage. Standard errors clustered at comune level in parentheses. Pre-2009 undocumented workers; post-2009 documented domestic (high P(undoc.)) + undocumented non-domestic. Column~(3) applies Stuart et al.\ (2014) propensity-score weights. Individual controls: gender, age, age\(^2\), education, years since migration. \sym{*}~\(p<0.10\), \sym{**}~\(p<0.05\), \sym{***}~\(p<0.01\).}" ///
             "\end{table}") ///
    nonotes nonumbers nomtitles ///
    posthead("&\multicolumn{1}{c}{(1)}&\multicolumn{1}{c}{(2)}&\multicolumn{1}{c}{(3)}\\[2pt]" ///
             "&\multicolumn{1}{c}{Basic}&\multicolumn{1}{c}{Controls}&\multicolumn{1}{c}{Weighted}\\[4pt]" ///
             "\hline") ///
    prefoot("\hline" ///
            "Individual controls &\multicolumn{1}{c}{}&\multicolumn{1}{c}{`dollar'\checkmark`dollar'}&\multicolumn{1}{c}{`dollar'\checkmark`dollar'}\\" ///
            "Year FE             &\multicolumn{1}{c}{`dollar'\checkmark`dollar'}&\multicolumn{1}{c}{`dollar'\checkmark`dollar'}&\multicolumn{1}{c}{`dollar'\checkmark`dollar'}\\" ///
            "Province FE         &\multicolumn{1}{c}{`dollar'\checkmark`dollar'}&\multicolumn{1}{c}{`dollar'\checkmark`dollar'}&\multicolumn{1}{c}{`dollar'\checkmark`dollar'}\\" ///
            "PS weights          &\multicolumn{1}{c}{}&\multicolumn{1}{c}{}&\multicolumn{1}{c}{`dollar'\checkmark`dollar'}\\")



* --- Part 8: Figure 3 -- Pre-trends (Raw) ---

* Analysis colour palette (locals for graph code)
local col_treat   "31 119 180"
local col_ctrl    "165 28 48"
local col_shade_t "31 119 180%20"
local col_shade_c "165 28 48%20"

preserve

collapse (mean) mean_lnwage=lnwage (sd) sd_lnwage=lnwage (count) n=lnwage, ///
    by(year domestic)
gen ci_lo = mean_lnwage - 1.96 * sd_lnwage / sqrt(n)
gen ci_hi = mean_lnwage + 1.96 * sd_lnwage / sqrt(n)

twoway (rarea ci_lo ci_hi year if domestic == 1, ///
            fcolor("`col_shade_t'") lwidth(none)) ///
       (rarea ci_lo ci_hi year if domestic == 0, ///
            fcolor("`col_shade_c'") lwidth(none)) ///
       (connected mean_lnwage year if domestic == 1, ///
            lcolor("`col_treat'") mcolor("`col_treat'") ///
            msymbol(circle) msize(medlarge) lwidth(medthick) lpattern(solid)) ///
       (connected mean_lnwage year if domestic == 0, ///
            lcolor("`col_ctrl'") mcolor("`col_ctrl'") ///
            msymbol(square) msize(medlarge) lwidth(medthick) lpattern(solid)), ///
       xline(2009.5, lpattern(dash) lcolor(gs6) lwidth(thin)) ///
       text(`=6.24' 2009.7 "Amnesty", placement(e) size(small) color(gs6)) ///
       legend(order(3 "Domestic (Treatment)" 4 "Non-domestic (Control)") ///
              rows(1) pos(6) region(lcolor(white)) size(small)) ///
       title("Mean Log Wages by Sector", size(medium)) ///
       xtitle("Year", size(small)) ytitle("Mean log monthly wage", size(small)) ///
       xlabel(2004(1)2013, labsize(small) angle(0)) ///
       ylabel(, labsize(small) grid glcolor(gs14) glpattern(dot)) ///
       graphregion(color(white) margin(small)) ///
       plotregion(lcolor(white))
graph export "$images/pretrends_raw.png", replace width(2400)
graph export "$images/pretrends_raw.pdf", replace

restore



* --- Part 9: Figure 4 -- Event Study ---

* Create year-specific interactions (reference: 2009)
forvalues y = 2004/2013 {
    cap drop domestic_`y'
    gen domestic_`y' = domestic * (year == `y')
}
drop domestic_2009  // Reference year

preserve
drop if year == 2013

* Weighted event study
reghdfe lnwage domestic_2004 domestic_2005 domestic_2006 domestic_2007 domestic_2008 ///
    domestic_2010 domestic_2011 domestic_2012 domestic_2013 ///
    domestic i.female age age2 i.education ysm ///
    [aweight=weight_cap5], ///
    absorb(year province) cluster(province)
estimates store event_study

* Plot event study
coefplot event_study, keep(domestic_*) vertical ///
    yline(0, lcolor(gs10) lpattern(solid) lwidth(thin)) ///
    xline(5.5, lpattern(dash) lcolor(gs6) lwidth(thin)) ///
    ciopts(lcolor("31 119 180") lwidth(medthick)) ///
    mcolor("31 119 180") msymbol(circle) msize(medlarge) ///
    title("Event Study: Domestic vs Non-Domestic Workers", size(medium)) ///
    subtitle("Reference year: 2009", size(small)) ///
    xtitle("Year", size(small)) ytitle("Coefficient on Domestic x Year", size(small)) ///
    xlabel(1 "2004" 2 "2005" 3 "2006" 4 "2007" 5 "2008" 6 "2010" 7 "2011" 8 "2012", ///
           labsize(small) angle(0)) ///
    ylabel(, labsize(small) grid glcolor(gs14) glpattern(dot)) ///
    graphregion(color(white) margin(small)) ///
    plotregion(lcolor(white))
graph export "$images/event_study.png", replace width(2400)
graph export "$images/event_study.pdf", replace

restore



* --- Part 9b: Triple Difference-in-Differences (DDD) ---
*
*  The DDD adds a third difference (irregular vs regular/citizen) to the
*  sector-based DiD.  Estimating equation:
*
*    ln w = α + β₁(Dom × Irreg × Post) + β₂(Dom × Post)
*           + β₃(Dom × Irreg) + β₄(Irreg × Post)
*           + β₅ Domestic + β₆ Undocumented + γ'X + δ_t + δ_p + ε
*
*  β₁ captures the ADDITIONAL wage change for irregular domestic workers
*  relative to: (i) regular domestic workers, (ii) irregular non-domestic,
*  and (iii) regular non-domestic workers.
*
*  Advantage over the main DiD:  the DDD uses the FULL sample (all legal
*  statuses, all sectors, ~52,000 obs), avoids propensity-score sample
*  selection, and controls for sector-specific and status-specific trends
*  simultaneously.
*
*  Undocumented definition: ps_simple == 3, which includes both no-permit
*  workers (original ps == 3) AND workers waiting for regularisation
*  (original ps == 4), consistent with the main analysis.

preserve

    use `fullsample_analysis', clear
    keep if inrange(year, 2004, 2013)
    drop if age == . | female == . | ysm == . | education == .

    * DDD interaction terms
    gen dom_post       = domestic * post
    gen dom_irreg      = domestic * irregular
    gen irreg_post     = irregular * post
    gen dom_irreg_post = domestic * irregular * post

    label var dom_post       "Domestic $\times$ Post"
    label var dom_irreg      "Domestic $\times$ Undocumented"
    label var irreg_post     "Undocumented $\times$ Post"
    label var dom_irreg_post "Domestic $\times$ Undocumented $\times$ Post"

    display ""
    display "========================================================================"
    display "TRIPLE DDD: Full sample"
    display "========================================================================"
    display "N = " _N
    display ""
    display "Cell sizes:"
    table domestic irregular post

    eststo clear

    * Col 1: Bare DDD (year + province FE only)
    reghdfe lnwage dom_irreg_post dom_post dom_irreg irreg_post ///
        domestic irregular post, ///
        absorb(year province) cluster(comune)
    estimates store ddd_1

    display "  Col 1:  DDD = " %7.4f _b[dom_irreg_post] ///
        "  SE = " %7.4f _se[dom_irreg_post]

    * Col 2: + Individual controls
    reghdfe lnwage dom_irreg_post dom_post dom_irreg irreg_post ///
        domestic irregular post ///
        i.female age age2 i.education ysm, ///
        absorb(year province) cluster(comune)
    estimates store ddd_2

    display "  Col 2:  DDD = " %7.4f _b[dom_irreg_post] ///
        "  SE = " %7.4f _se[dom_irreg_post]

    * Col 3: + Origin FE (preferred)
    reghdfe lnwage dom_irreg_post dom_post dom_irreg irreg_post ///
        domestic irregular post ///
        i.female age age2 i.education ysm, ///
        absorb(year province origin_macro) cluster(comune)
    estimates store ddd_3

    display "  Col 3:  DDD = " %7.4f _b[dom_irreg_post] ///
        "  SE = " %7.4f _se[dom_irreg_post]

    * Col 4: Province clustering (robustness)
    reghdfe lnwage dom_irreg_post dom_post dom_irreg irreg_post ///
        domestic irregular post ///
        i.female age age2 i.education ysm, ///
        absorb(year province origin_macro) cluster(province)
    estimates store ddd_4

    display "  Col 4:  DDD = " %7.4f _b[dom_irreg_post] ///
        "  SE = " %7.4f _se[dom_irreg_post]

    * Summary
    estimates table ddd_1 ddd_2 ddd_3 ddd_4, ///
        keep(dom_irreg_post dom_post dom_irreg irreg_post domestic irregular) b se

    * Export LaTeX table
    local dollar = char(36)
    esttab ddd_1 ddd_2 ddd_3 ///
        using "$tables/tab_ddd.tex", replace ///
        label se star(* 0.10 ** 0.05 *** 0.01) ///
        keep(dom_irreg_post dom_post dom_irreg irreg_post domestic irregular) ///
        order(dom_irreg_post dom_post dom_irreg irreg_post domestic irregular) ///
        coeflabels( ///
            dom_irreg_post "Dom.\ `dollar'\times`dollar' Undoc.\ `dollar'\times`dollar' Post" ///
            dom_post       "Dom.\ `dollar'\times`dollar' Post" ///
            dom_irreg      "Dom.\ `dollar'\times`dollar' Undoc." ///
            irreg_post     "Undoc.\ `dollar'\times`dollar' Post" ///
            domestic       "Domestic" ///
            irregular      "Undocumented" ///
        ) ///
        stats(N r2, fmt(%12.0fc %6.3f) labels("Observations" "\(R^2\)")) ///
        nonotes nonumbers nomtitles ///
        prehead("\begin{table}[htbp]\centering" ///
                "\def\sym#1{\ifmmode^{#1}\else\(^{#1}\)\fi}" ///
                "\caption{Triple-Difference: Effect of the 2009 Amnesty on Log Wages\label{tab:ddd}}" ///
                "\small" ///
                "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}l*{3}{c}}" ///
                "\hline\hline" ///
                "\\[-6pt]") ///
        posthead("&\multicolumn{1}{c}{(1)}&\multicolumn{1}{c}{(2)}&\multicolumn{1}{c}{(3)}\\[2pt]" ///
                 "&\multicolumn{1}{c}{Baseline}&\multicolumn{1}{c}{Controls}&\multicolumn{1}{c}{Preferred}\\[4pt]" ///
                 "\hline") ///
        prefoot("\hline") ///
        postfoot("\\[-6pt]" ///
                 "Individual controls && `dollar'\checkmark`dollar' & `dollar'\checkmark`dollar' \\" ///
                 "Origin FE           &&& `dollar'\checkmark`dollar' \\" ///
                 "Year FE             & `dollar'\checkmark`dollar' & `dollar'\checkmark`dollar' & `dollar'\checkmark`dollar' \\" ///
                 "Province FE         & `dollar'\checkmark`dollar' & `dollar'\checkmark`dollar' & `dollar'\checkmark`dollar' \\" ///
                 "Clustering          & Comune & Comune & Comune \\[2pt]" ///
                 "\hline\hline" ///
                 "\end{tabular*}" ///
                 "\medskip" ///
                 "\parbox{\textwidth}{\footnotesize\textit{Notes:} Dependent variable: log monthly net income. Standard errors in parentheses. \sym{*}~\(p<0.10\), \sym{**}~\(p<0.05\), \sym{***}~\(p<0.01\). Individual controls: female, age, age\(^2\), education dummies, years since migration. The undocumented category includes workers without a permit and those awaiting regularisation.}" ///
                 "\end{table}")



    * --- Part 9c: DDD Event Study ---
    *  Year-by-year triple interaction (reference: 2009)

    display ""
    display "========================================================================"
    display "DDD EVENT STUDY"
    display "========================================================================"

    forvalues y = 2004/2013 {
        if `y' != 2009 {
            gen dom_irreg_`y' = domestic * irregular * (year == `y')
            label var dom_irreg_`y' "Dom x Irreg x Year `y'"
        }
    }

    reghdfe lnwage ///
        dom_irreg_2004 dom_irreg_2005 dom_irreg_2006 dom_irreg_2007 dom_irreg_2008 ///
        dom_irreg_2010 dom_irreg_2011 dom_irreg_2012 dom_irreg_2013 ///
        dom_post dom_irreg irreg_post ///
        domestic irregular post ///
        i.female age age2 i.education ysm, ///
        absorb(year province origin_macro) cluster(comune)
    estimates store ddd_event

    display ""
    display "DDD Event Study Coefficients (ref = 2009):"
    forvalues y = 2004/2013 {
        if `y' != 2009 {
            display "  `y':  " %8.4f _b[dom_irreg_`y'] ///
                "  SE = " %8.4f _se[dom_irreg_`y']
        }
        else {
            display "  `y':  0.0000  (reference)"
        }
    }

    * Build plotting dataset (save current data to tempfile to avoid nested preserve)
    tempfile ddd_maindata
    save `ddd_maindata'

    clear
    set obs 10
    gen year = _n + 2003
    gen coeff = .
    gen se = .
    gen ci_lo = .
    gen ci_hi = .

    quietly estimates restore ddd_event

    forvalues y = 2004/2013 {
        local row = `y' - 2003
        if `y' != 2009 {
            replace coeff = _b[dom_irreg_`y'] in `row'
            replace se    = _se[dom_irreg_`y'] in `row'
            replace ci_lo = _b[dom_irreg_`y'] - 1.96 * _se[dom_irreg_`y'] in `row'
            replace ci_hi = _b[dom_irreg_`y'] + 1.96 * _se[dom_irreg_`y'] in `row'
        }
        else {
            replace coeff = 0 in `row'
            replace se    = 0 in `row'
            replace ci_lo = 0 in `row'
            replace ci_hi = 0 in `row'
        }
    }

    twoway (rarea ci_lo ci_hi year, color("31 119 180%25") lwidth(none)) ///
           (connected coeff year, lcolor("31 119 180") mcolor("31 119 180") ///
                msymbol(O) msize(medium) lwidth(medthick)), ///
           xline(2009.5, lpattern(dash) lcolor(gs8)) ///
           yline(0, lcolor(gs10) lpattern(solid)) ///
           xlabel(2004(1)2013, labsize(small)) ///
           ylabel(, angle(0) format(%6.2f) labsize(small) nogrid) ///
           xtitle("Year", size(small)) ///
           ytitle("Coefficient (ref: 2009)", size(small)) ///
           title("DDD Event Study: Domestic x Undocumented x Year", size(medium)) ///
           legend(off) ///
           graphregion(color(white)) plotregion(color(white))

    graph export "$images/ddd_event_study.pdf", replace
    graph export "$images/ddd_event_study.png", replace width(2400)

    * Reload the DDD data
    use `ddd_maindata', clear

    * Clean up
    forvalues y = 2004/2013 {
        if `y' != 2009 {
            cap drop dom_irreg_`y'
        }
    }


    * --- Part 9d: DDD Heterogeneity ---

    * By Gender
    reghdfe lnwage dom_irreg_post dom_post dom_irreg irreg_post ///
        domestic irregular post ///
        age age2 i.education ysm ///
        if female == 1, ///
        absorb(year province origin_macro) cluster(comune)
    estimates store ddd_het_fem

    reghdfe lnwage dom_irreg_post dom_post dom_irreg irreg_post ///
        domestic irregular post ///
        age age2 i.education ysm ///
        if female == 0, ///
        absorb(year province origin_macro) cluster(comune)
    estimates store ddd_het_male

    * By Education
    reghdfe lnwage dom_irreg_post dom_post dom_irreg irreg_post ///
        domestic irregular post ///
        i.female age age2 ysm ///
        if educ_cat == 1, ///
        absorb(year province origin_macro) cluster(comune)
    estimates store ddd_het_lowedu

    reghdfe lnwage dom_irreg_post dom_post dom_irreg irreg_post ///
        domestic irregular post ///
        i.female age age2 ysm ///
        if educ_cat >= 2 & educ_cat != ., ///
        absorb(year province origin_macro) cluster(comune)
    estimates store ddd_het_hiedu

    * By YSM
    reghdfe lnwage dom_irreg_post dom_post dom_irreg irreg_post ///
        domestic irregular post ///
        i.female age age2 i.education ///
        if ysm < 5, ///
        absorb(year province origin_macro) cluster(comune)
    estimates store ddd_het_recent

    reghdfe lnwage dom_irreg_post dom_post dom_irreg irreg_post ///
        domestic irregular post ///
        i.female age age2 i.education ///
        if ysm >= 5, ///
        absorb(year province origin_macro) cluster(comune)
    estimates store ddd_het_estab

    * Summary
    display ""
    display "========================================================================"
    display "DDD HETEROGENEITY SUMMARY (new undocumented def incl. ps==4)"
    display "========================================================================"

    estimates table ddd_het_fem ddd_het_male ddd_het_lowedu ddd_het_hiedu ///
        ddd_het_recent ddd_het_estab, keep(dom_irreg_post) b se

    * Export table
    local dollar = char(36)
    esttab ddd_het_fem ddd_het_male ddd_het_lowedu ddd_het_hiedu ///
        ddd_het_recent ddd_het_estab ///
        using "$tables/tab_ddd_heterogeneity.tex", replace ///
        label se star(* 0.10 ** 0.05 *** 0.01) ///
        keep(dom_irreg_post) ///
        coeflabels(dom_irreg_post "Dom. `dollar'\times`dollar' Undoc. `dollar'\times`dollar' Post") ///
        stats(N r2, fmt(%12.0fc %6.3f) labels("Observations" "\(R^2\)")) ///
        nonotes nonumbers nomtitles ///
        prehead("\begin{table}[htbp]\centering" ///
                "\def\sym#1{\ifmmode^{#1}\else\(^{#1}\)\fi}" ///
                "\caption{Triple-Difference Heterogeneity Analysis\label{tab:ddd_het}}" ///
                "\small" ///
                "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}l*{6}{c}}" ///
                "\hline\hline" ///
                "\\[-6pt]") ///
        posthead("&\multicolumn{1}{c}{(1)}&\multicolumn{1}{c}{(2)}&\multicolumn{1}{c}{(3)}&\multicolumn{1}{c}{(4)}&\multicolumn{1}{c}{(5)}&\multicolumn{1}{c}{(6)}\\[2pt]" ///
                 "&\multicolumn{1}{c}{Female}&\multicolumn{1}{c}{Male}&\multicolumn{1}{c}{Low Ed.}&\multicolumn{1}{c}{High Ed.}&\multicolumn{1}{c}{YSM`dollar'<`dollar'5}&\multicolumn{1}{c}{YSM`dollar'\geq`dollar'5}\\[4pt]" ///
                 "\hline") ///
        prefoot("\hline") ///
        postfoot("\\[-6pt]" ///
                 "\hline\hline" ///
                 "\end{tabular*}" ///
                 "\medskip" ///
                 "\parbox{\textwidth}{\footnotesize\textit{Notes:} Standard errors in parentheses, clustered at the comune level. \sym{*}~`dollar'p<0.10`dollar', \sym{**}~`dollar'p<0.05`dollar', \sym{***}~`dollar'p<0.01`dollar'. All regressions include year, province, and origin-macro-region FE. Low Ed.\ = no degree or compulsory; High Ed.\ = secondary or above. The undocumented category includes workers without a permit and those awaiting regularisation.}" ///
                 "\end{table}")

restore



* ===== APPENDIX =====


* --- Part 10: Table 4 -- Sample Size by Year and Legal Status ---

preserve

use `fullsample', clear

collapse (count) N = earnings, by(year ps_simple)
reshape wide N, i(year) j(ps_simple)
rename N1 N_cit
rename N2 N_reg
rename N3 N_irr
gen N_total = N_cit + N_reg + N_irr

* Replace missing with zero (years with no obs in a cell)
foreach v of varlist N_cit N_reg N_irr {
    replace `v' = 0 if missing(`v')
}
replace N_total = N_cit + N_reg + N_irr

* Compute totals across all years
quietly summarize N_cit
local tot_cit : display %12.0fc r(sum)
quietly summarize N_reg
local tot_reg : display %12.0fc r(sum)
quietly summarize N_irr
local tot_irr : display %12.0fc r(sum)
quietly summarize N_total
local tot_all : display %12.0fc r(sum)
local tot_cit = strtrim("`tot_cit'")
local tot_reg = strtrim("`tot_reg'")
local tot_irr = strtrim("`tot_irr'")
local tot_all = strtrim("`tot_all'")

* Write LaTeX
file open tex using "$tables\tabA1_sample_size.tex", write replace

file write tex "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}lcccc}" _n
file write tex "\hline\hline" _n
file write tex "\\[-6pt]" _n
file write tex "Year & Citizen & Documented & Undocumented & Total \\[4pt]" _n
file write tex "\hline" _n

levelsof year, local(years)
foreach yr of local years {
    quietly summarize N_cit   if year == `yr'
    local nc : display %12.0fc r(mean)
    quietly summarize N_reg   if year == `yr'
    local nr : display %12.0fc r(mean)
    quietly summarize N_irr   if year == `yr'
    local ni : display %12.0fc r(mean)
    quietly summarize N_total if year == `yr'
    local nt : display %12.0fc r(mean)

    local nc = strtrim("`nc'")
    local nr = strtrim("`nr'")
    local ni = strtrim("`ni'")
    local nt = strtrim("`nt'")

    file write tex "`yr' & `nc' & `nr' & `ni' & `nt' \\" _n
}

file write tex "\hline" _n
file write tex "Total & `tot_cit' & `tot_reg' & `tot_irr' & `tot_all' \\" _n
file write tex "\hline\hline" _n
file write tex "\end{tabular*}" _n

file close tex

restore



* --- Part 11: Table 5 -- Sample Composition by Legal Status ---

preserve

use `fullsample', clear

foreach s in 1 2 3 {

    * Total N for this group
    count if ps_simple == `s'
    local Ntot_`s' = r(N)
    local Ndisp_`s' : display %12.0fc r(N)
    local Ndisp_`s' = strtrim("`Ndisp_`s''")

    * Female (%)
    count if ps_simple == `s' & female == 1
    local pfem_`s' : display %4.1f (r(N) / `Ntot_`s'') * 100
    local pfem_`s' = strtrim("`pfem_`s''")

    * Mean age
    quietly summarize age if ps_simple == `s', meanonly
    local mage_`s' : display %4.1f r(mean)
    local mage_`s' = strtrim("`mage_`s''")

    * Mean YSM
    quietly summarize ysm if ps_simple == `s', meanonly
    local mysm_`s' : display %4.1f r(mean)
    local mysm_`s' = strtrim("`mysm_`s''")

    * Mean earnings and SD
    quietly summarize earnings if ps_simple == `s', meanonly
    local mean_earn_`s' : display %9.0fc r(mean)
    local mean_earn_`s' = strtrim("`mean_earn_`s''")
    quietly summarize earnings if ps_simple == `s', detail
    local sd_earn_`s' : display %9.0fc r(sd)
    local sd_earn_`s' = strtrim("`sd_earn_`s''")

    * Education distribution (%)
    count if ps_simple == `s' & !missing(education)
    local Nedu_`s' = r(N)
    forvalues e = 1/4 {
        count if ps_simple == `s' & education == `e'
        local pe`e'_`s' : display %4.1f (r(N) / `Nedu_`s'') * 100
        local pe`e'_`s' = strtrim("`pe`e'_`s''")
    }
}

* Write LaTeX
file open tex using "$tables\tabA2_composition.tex", write replace

file write tex "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}lccc}" _n
file write tex "\hline\hline" _n
file write tex "\\[-6pt]" _n
file write tex " & Citizen & Documented & Undocumented \\[4pt]" _n
file write tex "\hline" _n

file write tex "Observations" " & `Ndisp_1' & `Ndisp_2' & `Ndisp_3' \\[6pt]" _n

file write tex "\multicolumn{4}{@{}l}{\textit{Earnings}} \\[3pt]" _n
file write tex "\quad Mean monthly (\euro)" " & `mean_earn_1' & `mean_earn_2' & `mean_earn_3' \\" _n
file write tex "\quad {\small (Std.\ Dev.)}"   " & {\small `sd_earn_1'} & {\small `sd_earn_2'} & {\small `sd_earn_3'} \\[6pt]" _n

file write tex "\multicolumn{4}{@{}l}{\textit{Demographics}} \\[3pt]" _n
file write tex "\quad Female (\%)"  " & `pfem_1' & `pfem_2' & `pfem_3' \\" _n
file write tex "\quad Mean age"     " & `mage_1' & `mage_2' & `mage_3' \\" _n
file write tex "\quad Mean YSM"     " & `mysm_1' & `mysm_2' & `mysm_3' \\" _n
file write tex "\hline" _n

file write tex "\multicolumn{4}{@{}l}{\textit{Education (\%)}} \\[3pt]" _n
file write tex "\quad No degree"   " & `pe1_1' & `pe1_2' & `pe1_3' \\" _n
file write tex "\quad Compulsory"  " & `pe2_1' & `pe2_2' & `pe2_3' \\" _n
file write tex "\quad Secondary"   " & `pe3_1' & `pe3_2' & `pe3_3' \\" _n
file write tex "\quad University"  " & `pe4_1' & `pe4_2' & `pe4_3' \\" _n

file write tex "\hline\hline" _n
file write tex "\end{tabular*}" _n

file close tex

restore



* --- Part 12: Table 6 -- Earnings by Sector ---

preserve

use `fullsample', clear

* Sector labels for table
local sec_1 "Domestic/care"
local sec_2 "Manufacturing/construction"
local sec_3 "Services/retail"
local sec_4 "Agriculture"
local sec_5 "Other"

* Calculate sample sizes by sector
foreach s in 1 2 3 {
    forvalues sec = 1/5 {
        quietly count if ps_simple == `s' & sector == `sec'
        if r(N) >= 10 {
            local n`sec'_`s' : display %9.0fc r(N)
            local n`sec'_`s' = strtrim("`n`sec'_`s''")
        }
        else {
            local n`sec'_`s' "---"
        }
    }
}

* Calculate mean earnings by sector
foreach s in 1 2 3 {
    forvalues sec = 1/5 {
        capture quietly summarize earnings if ps_simple == `s' & sector == `sec'
        if _rc == 0 & r(N) >= 10 {
            local w`sec'_`s' : display %9.0fc r(mean)
            local w`sec'_`s' = strtrim("`w`sec'_`s''")
        }
        else {
            local w`sec'_`s' "---"
        }
    }
}

* Write LaTeX
file open tex using "$tables\tabA3_wage_detailed.tex", write replace

file write tex "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}lccc}" _n
file write tex "\hline\hline" _n
file write tex "\\[-6pt]" _n
file write tex " & Citizen & Documented & Undocumented \\[4pt]" _n

* Panel A: Sample sizes
file write tex "\hline" _n
file write tex "\multicolumn{4}{@{}l}{\textit{Panel A: Sample Size by Sector}} \\[3pt]" _n
forvalues sec = 1/5 {
    file write tex "\quad `sec_`sec''" " & `n`sec'_1' & `n`sec'_2' & `n`sec'_3' \\" _n
}

* Panel B: Mean earnings
file write tex "\hline" _n
file write tex "\multicolumn{4}{@{}l}{\textit{Panel B: Mean Monthly Earnings (\euro)}} \\[3pt]" _n
forvalues sec = 1/5 {
    file write tex "\quad `sec_`sec''" " & `w`sec'_1' & `w`sec'_2' & `w`sec'_3' \\" _n
}

file write tex "\hline\hline" _n
file write tex "\end{tabular*}" _n

file close tex

restore



* --- Part 13: Table 7 -- Balance Table + Figure 9 -- Common Support ---

* Create education dummies for balance table
cap drop educ_low_bal educ_mid_bal educ_high_bal
gen educ_low_bal  = (educ_cat == 1) if educ_cat != .
gen educ_mid_bal  = (educ_cat == 2) if educ_cat != .
gen educ_high_bal = (educ_cat == 3) if educ_cat != .

* --- Write LaTeX table ---
file open balfile using "$tables/balance_table.tex", write replace

file write balfile "\begin{table}[htbp]\centering" _n
file write balfile "\def\sym#1{\ifmmode^{#1}\else\(^{#1}\)\fi}" _n
file write balfile "\caption{Covariate Balance Before and After Reweighting\label{tab:balance}}" _n
file write balfile "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}l*{4}{c}c}" _n
file write balfile "\hline\hline" _n
file write balfile "\\[-6pt]" _n
file write balfile "  & Domestic & Domestic & Non-domestic & Non-domestic & Max \\[2pt]" _n
file write balfile "  & Pre & Post & Pre & Post & " _char(36) "|" _char(36) "SMD" _char(36) "|" _char(36) " \\[4pt]" _n

* === Panel A: Unweighted ===
file write balfile "\hline" _n
file write balfile "\multicolumn{6}{l}{\textit{Panel A: Unweighted means}} \\" _n
file write balfile "\addlinespace" _n

foreach v in female age ysm p_irreg educ_low_bal educ_mid_bal educ_high_bal {

    if "`v'" == "female"        local lab "Female"
    if "`v'" == "age"           local lab "Age"
    if "`v'" == "ysm"           local lab "Years since migration"
    if "`v'" == "p_irreg"       local lab "P(Undocumented)"
    if "`v'" == "educ_low_bal"  local lab "Low education"
    if "`v'" == "educ_mid_bal"  local lab "Medium education"
    if "`v'" == "educ_high_bal" local lab "High education"

    * Unweighted means and SDs for each group
    forvalues g = 1/4 {
        quietly summarize `v' if group == `g'
        local um`g' = r(mean)
        local usd`g' = r(sd)
        if "`v'" == "age" | "`v'" == "ysm" {
            local m`g'_fmt : display %5.1f r(mean)
        }
        else {
            local m`g'_fmt : display %5.3f r(mean)
        }
    }

    * Max |SMD| vs target group (group 1)
    local max_smd = 0
    forvalues g = 2/4 {
        local pooled_sd = sqrt((`usd1'^2 + `usd`g''^2) / 2)
        if `pooled_sd' > 0.001 {
            local this_smd = abs((`um1' - `um`g'') / `pooled_sd')
        }
        else {
            local this_smd = 0
        }
        if `this_smd' > `max_smd' local max_smd = `this_smd'
    }
    local smd_fmt : display %5.2f `max_smd'

    file write balfile "`lab' & `m1_fmt' & `m2_fmt' & `m3_fmt' & `m4_fmt' & `smd_fmt' \\" _n
}

* === Panel B: Weighted ===
file write balfile "\addlinespace" _n
file write balfile "\hline" _n
file write balfile "\multicolumn{6}{l}{\textit{Panel B: Weighted means}} \\" _n
file write balfile "\addlinespace" _n

foreach v in female age ysm p_irreg educ_low_bal educ_mid_bal educ_high_bal {

    if "`v'" == "female"        local lab "Female"
    if "`v'" == "age"           local lab "Age"
    if "`v'" == "ysm"           local lab "Years since migration"
    if "`v'" == "p_irreg"       local lab "P(Undocumented)"
    if "`v'" == "educ_low_bal"  local lab "Low education"
    if "`v'" == "educ_mid_bal"  local lab "Medium education"
    if "`v'" == "educ_high_bal" local lab "High education"

    * Weighted means and SDs for each group
    forvalues g = 1/4 {
        quietly summarize `v' [aw=weight_cap5] if group == `g'
        local wm`g' = r(mean)
        local wsd`g' = r(sd)
        if "`v'" == "age" | "`v'" == "ysm" {
            local m`g'_fmt : display %5.1f r(mean)
        }
        else {
            local m`g'_fmt : display %5.3f r(mean)
        }
    }

    * Max |SMD| weighted vs target group (group 1)
    local max_wsmd = 0
    forvalues g = 2/4 {
        local pooled_wsd = sqrt((`wsd1'^2 + `wsd`g''^2) / 2)
        if `pooled_wsd' > 0.001 {
            local this_wsmd = abs((`wm1' - `wm`g'') / `pooled_wsd')
        }
        else {
            local this_wsmd = 0
        }
        if `this_wsmd' > `max_wsmd' local max_wsmd = `this_wsmd'
    }
    local smd_fmt : display %5.2f `max_wsmd'

    file write balfile "`lab' & `m1_fmt' & `m2_fmt' & `m3_fmt' & `m4_fmt' & `smd_fmt' \\" _n
}

* Observations
file write balfile "\addlinespace" _n
file write balfile "\hline" _n
forvalues g = 1/4 {
    quietly count if group == `g'
    local n`g' : display %9.0fc r(N)
}
file write balfile "Observations & `n1' & `n2' & `n3' & `n4' & \\" _n

* Footer
file write balfile "\hline\hline" _n
file write balfile "\end{tabular*}" _n
file write balfile "\medskip" _n
file write balfile "\parbox{\textwidth}{\footnotesize\textit{Notes:} Target group: Domestic, Pre (treated sector, pre-amnesty). Weights follow Stuart et al.\ (2014), capped at 5. Max " _char(36) "|" _char(36) "SMD" _char(36) "|" _char(36) ": largest absolute standardised mean difference vs.\ target group.}" _n
file write balfile "\end{table}" _n

file close balfile


* Common Support Figure

* Distribution of P(irregular) -- the propensity score used to identify
* likely amnesty beneficiaries -- by treatment-time group.
* Overlap demonstrates common support for the Stuart et al. reweighting.
twoway (kdensity p_irreg if group == 1, ///
            lcolor("31 119 180") lwidth(medthick) lpattern(solid) ///
            fcolor("31 119 180%15") recast(area)) ///
       (kdensity p_irreg if group == 2, ///
            lcolor("214 39 40") lwidth(medthick) lpattern(dash) ///
            fcolor("214 39 40%15") recast(area)) ///
       (kdensity p_irreg if group == 3, ///
            lcolor("44 160 44") lwidth(medthick) lpattern(longdash) ///
            fcolor("44 160 44%15") recast(area)) ///
       (kdensity p_irreg if group == 4, ///
            lcolor("255 127 14") lwidth(medthick) lpattern(shortdash) ///
            fcolor("255 127 14%15") recast(area)), ///
       legend(order(1 "Domestic, Pre (target)" 2 "Domestic, Post" ///
                    3 "Non-domestic, Pre" 4 "Non-domestic, Post") ///
              rows(2) size(small) position(1) ring(0) region(lcolor(white))) ///
       title("Common Support: P(Undocumented) by Treatment-Time Group", size(medium)) ///
       xtitle("Estimated P(Undocumented)", size(small)) ///
       ytitle("Density", size(small)) ///
       ylabel(, labsize(small) grid glcolor(gs14) glpattern(dot)) ///
       xlabel(, labsize(small)) ///
       graphregion(color(white) margin(small)) ///
       plotregion(lcolor(white))

graph export "$images/common_support.pdf", replace
graph export "$images/common_support.png", replace width(2400)

* Clean up temporary variables
drop educ_low_bal educ_mid_bal educ_high_bal



* --- Part 14: Table 8 -- First Stage ---

* For first stage, we need the broader (full) sample
preserve

use `fullsample', clear
drop if age == . | female == . | ysm == .

* First-stage: Effect of amnesty eligibility on regularization
reghdfe regular domestic##post i.female age i.education ysm, ///
    absorb(year province) cluster(province)
estimates store first_stage

* Export first-stage table
esttab first_stage using "$tables/first_stage.tex", replace ///
    label se star(* 0.10 ** 0.05 *** 0.01) ///
    keep(1.domestic 1.domestic#1.post) ///
    coeflabels(1.domestic "Domestic" 1.domestic#1.post "Domestic x Post") ///
    stats(N r2, fmt(%12.0fc %6.3f) labels("Observations" "R-squared")) ///
    prehead("\begin{table}[htbp]\centering" ///
            "\def\sym#1{\ifmmode^{#1}\else\(^{#1}\)\fi}" ///
            "\caption{First Stage: Effect of Amnesty Eligibility on Regularization\label{tab:firststage}}" ///
            "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}l*{1}{c}}" ///
            "\hline\hline" ///
            "\\[-6pt]") ///
    posthead("&\multicolumn{1}{c}{(1)}\\[2pt]" ///
             "&\multicolumn{1}{c}{Documented}\\[4pt]" ///
             "\hline") ///
    postfoot("\hline\hline" ///
             "\end{tabular*}" ///
             "\medskip" ///
             "\parbox{\textwidth}{\footnotesize\textit{Notes:} Dependent variable: documented status (1 = has permit). Standard errors in parentheses. Domestic workers eligible for 2009 amnesty; non-domestic not eligible. Post main effect absorbed by year fixed effects. \sym{*}~\(p<0.10\), \sym{**}~\(p<0.05\), \sym{***}~\(p<0.01\).}" ///
             "\end{table}") ///
    nonotes nonumbers nomtitles

restore



* --- Part 15: Table 9 -- Placebo Tests ---

preserve

* Use only pre-2009 data
keep if year < 2009

* Placebo 2005
gen post_p2005 = (year >= 2005)
gen dom_post_p2005 = domestic * post_p2005

quietly reghdfe lnwage dom_post_p2005 domestic post_p2005 ///
    i.female age age2 i.education ysm ///
    [aw=weight_cap5], ///
    absorb(year province) cluster(province)
estimates store placebo_2005

* Placebo 2006
gen post_p2006 = (year >= 2006)
gen dom_post_p2006 = domestic * post_p2006

quietly reghdfe lnwage dom_post_p2006 domestic post_p2006 ///
    i.female age age2 i.education ysm ///
    [aw=weight_cap5], ///
    absorb(year province) cluster(province)
estimates store placebo_2006

* Placebo 2007
gen post_p2007 = (year >= 2007)
gen dom_post_p2007 = domestic * post_p2007

quietly reghdfe lnwage dom_post_p2007 domestic post_p2007 ///
    i.female age age2 i.education ysm ///
    [aw=weight_cap5], ///
    absorb(year province) cluster(province)
estimates store placebo_2007

restore

estimates table placebo_2005 placebo_2006 placebo_2007, ///
    keep(dom_post_p2005 dom_post_p2006 dom_post_p2007) b se

* Export placebo table
esttab placebo_2005 placebo_2006 placebo_2007 using "$tables/placebo_tests.tex", replace ///
    label se star(* 0.10 ** 0.05 *** 0.01) ///
    keep(dom_post_p2005 dom_post_p2006 dom_post_p2007) ///
    coeflabels(dom_post_p2005 "Domestic x Post 2005" ///
               dom_post_p2006 "Domestic x Post 2006" ///
               dom_post_p2007 "Domestic x Post 2007") ///
    stats(N r2, fmt(%12.0fc %6.4f) labels("Observations" "R-squared")) ///
    nonotes nonumbers nomtitles ///
    prehead("\begin{table}[htbp]\centering" ///
            "\def\sym#1{\ifmmode^{#1}\else\(^{#1}\)\fi}" ///
            "\caption{Placebo Tests: Fake Amnesty Dates (Pre-2009 Data Only)\label{tab:placebo}}" ///
            "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}l*{3}{c}}" ///
            "\hline\hline" ///
            "\\[-6pt]") ///
    posthead("&\multicolumn{1}{c}{(1)}&\multicolumn{1}{c}{(2)}&\multicolumn{1}{c}{(3)}\\[2pt]" ///
             "&\multicolumn{1}{c}{Placebo 2005}&\multicolumn{1}{c}{Placebo 2006}&\multicolumn{1}{c}{Placebo 2007}\\[4pt]" ///
             "\hline") ///
    postfoot("\hline\hline" ///
             "\end{tabular*}" ///
             "\medskip" ///
             "\parbox{\textwidth}{\footnotesize\textit{Notes:} Dependent variable: log monthly wage. Standard errors in parentheses. Uses only pre-2009 data. 2005 and 2007 should show no effect (no amnesty). 2006 may show effect due to 2006 general amnesty (validates design). \sym{*}~\(p<0.10\), \sym{**}~\(p<0.05\), \sym{***}~\(p<0.01\).}" ///
             "\end{table}")



* --- Part 16: Table 10 -- Threshold Sensitivity ---

foreach thresh in 75 66 50 {
    preserve

    use `fullsample_analysis', clear

    * Apply threshold
    egen pval = pctile(p_irreg), p(`thresh')
    gen high_p = (p_irreg >= pval)

    * Construct sample
    gen in_sample = 0
    replace in_sample = 1 if pre2009 == 1 & irregular == 1
    replace in_sample = 1 if post == 1 & domestic == 1 & regular == 1 & high_p == 1
    replace in_sample = 1 if post == 1 & domestic == 0 & irregular == 1

    keep if in_sample == 1
    drop if age == . | female == . | ysm == . | education == .

    * Stuart weights
    gen group = cond(domestic==1 & post==0, 1, cond(domestic==1 & post==1, 2, cond(domestic==0 & post==0, 3, 4)))

    quietly logit domestic i.female i.age_cat i.educ_cat i.ysm_cat i.origin_macro i.region, iterate(50)
    predict p_dom, pr
    quietly logit post i.female i.age_cat i.educ_cat i.ysm_cat i.origin_macro i.region, iterate(50)
    predict p_post_hat, pr

    gen phat1 = p_dom * (1 - p_post_hat)
    gen wt = phat1 / (cond(group==1, phat1, cond(group==2, p_dom*p_post_hat, cond(group==3, (1-p_dom)*(1-p_post_hat), (1-p_dom)*p_post_hat))))
    replace wt = min(wt, 5)

    gen domestic_post = domestic * post

    quietly reghdfe lnwage domestic_post domestic post ///
        i.female age age2 i.education ysm [aw=wt], ///
        absorb(year province) cluster(province)
    estimates store thresh_p`thresh'

    restore
}

estimates table thresh_p75 thresh_p66 thresh_p50, keep(domestic_post) b se

* Export
esttab thresh_p75 thresh_p66 thresh_p50 using "$tables/threshold_sensitivity.tex", replace ///
    label se star(* 0.10 ** 0.05 *** 0.01) ///
    keep(domestic_post) ///
    coeflabels(domestic_post "Domestic x Post") ///
    stats(N r2, fmt(%12.0fc %6.3f) labels("Observations" "R-squared")) ///
    nonotes nonumbers nomtitles ///
    prehead("\begin{table}[htbp]\centering" ///
            "\def\sym#1{\ifmmode^{#1}\else\(^{#1}\)\fi}" ///
            "\caption{Sensitivity to P(Undocumented) Threshold\label{tab:threshold}}" ///
            "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}l*{3}{c}}" ///
            "\hline\hline" ///
            "\\[-6pt]") ///
    posthead("&\multicolumn{1}{c}{(1)}&\multicolumn{1}{c}{(2)}&\multicolumn{1}{c}{(3)}\\[2pt]" ///
             "&\multicolumn{1}{c}{Top Quartile (P75)}&\multicolumn{1}{c}{Top Tercile (P66)}&\multicolumn{1}{c}{Above Median (P50)}\\[4pt]" ///
             "\hline") ///
    postfoot("\hline\hline" ///
             "\end{tabular*}" ///
             "\medskip" ///
             "\parbox{\textwidth}{\footnotesize\textit{Notes:} Dependent variable: log monthly wage. Standard errors in parentheses. Main specification uses P75 threshold. Results stable across thresholds. \sym{*}~\(p<0.10\), \sym{**}~\(p<0.05\), \sym{***}~\(p<0.01\).}" ///
             "\end{table}")



* --- Part 17: Table 11 -- Heterogeneity ---

* By Gender
quietly reghdfe lnwage domestic_post domestic post ///
    age age2 i.education ysm [aw=weight_cap5] if female == 1, ///
    absorb(year province) cluster(province)
estimates store het_female

quietly reghdfe lnwage domestic_post domestic post ///
    age age2 i.education ysm [aw=weight_cap5] if female == 0, ///
    absorb(year province) cluster(province)
estimates store het_male

estimates table het_female het_male, keep(domestic_post) b se

* By YSM
gen ysm_short = (ysm < 5)

quietly reghdfe lnwage domestic_post domestic post ///
    i.female age age2 i.education [aw=weight_cap5] if ysm_short == 1, ///
    absorb(year province) cluster(province)
estimates store het_ysm_short

quietly reghdfe lnwage domestic_post domestic post ///
    i.female age age2 i.education [aw=weight_cap5] if ysm_short == 0, ///
    absorb(year province) cluster(province)
estimates store het_ysm_long

estimates table het_ysm_short het_ysm_long, keep(domestic_post) b se

* By Education
gen educ_low = (education <= 2)

quietly reghdfe lnwage domestic_post domestic post ///
    i.female age age2 ysm [aw=weight_cap5] if educ_low == 1, ///
    absorb(year province) cluster(province)
estimates store het_educ_low

quietly reghdfe lnwage domestic_post domestic post ///
    i.female age age2 ysm [aw=weight_cap5] if educ_low == 0, ///
    absorb(year province) cluster(province)
estimates store het_educ_high

estimates table het_educ_low het_educ_high, keep(domestic_post) b se

* Export heterogeneity table
esttab het_female het_male het_ysm_short het_ysm_long het_educ_low het_educ_high ///
    using "$tables/heterogeneity.tex", replace ///
    label se star(* 0.10 ** 0.05 *** 0.01) ///
    keep(domestic_post) ///
    coeflabels(domestic_post "Domestic x Post") ///
    stats(N r2, fmt(%12.0fc %6.4f) labels("Observations" "R-squared")) ///
    nonotes nonumbers nomtitles ///
    prehead("\begin{table}[htbp]\centering" ///
            "\def\sym#1{\ifmmode^{#1}\else\(^{#1}\)\fi}" ///
            "\caption{Heterogeneity Analysis\label{tab:heterogeneity}}" ///
            "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}l*{6}{c}}" ///
            "\hline\hline" ///
            "\\[-6pt]") ///
    posthead("&\multicolumn{1}{c}{(1)}&\multicolumn{1}{c}{(2)}&\multicolumn{1}{c}{(3)}&\multicolumn{1}{c}{(4)}&\multicolumn{1}{c}{(5)}&\multicolumn{1}{c}{(6)}\\[2pt]" ///
             "&\multicolumn{1}{c}{Female}&\multicolumn{1}{c}{Male}&\multicolumn{1}{c}{YSM<5}&\multicolumn{1}{c}{YSM>=5}&\multicolumn{1}{c}{Low Educ}&\multicolumn{1}{c}{High Educ}\\[4pt]" ///
             "\hline") ///
    postfoot("\hline\hline" ///
             "\end{tabular*}" ///
             "\medskip" ///
             "\parbox{\textwidth}{\footnotesize\textit{Notes:} Dependent variable: log monthly wage. Standard errors in parentheses. Each column estimates the weighted DiD on the indicated subsample. Individual controls, year, and province FE included. \sym{*}~\(p<0.10\), \sym{**}~\(p<0.05\), \sym{***}~\(p<0.01\).}" ///
             "\end{table}")



* --- Part 18: Table 12 + Figure 5 -- Monopsony Test ---
*
*  Logic (Manning 2003, Webber 2015):
*  Under monopsony, identical workers earn different wages because employers
*  extract different rents. This inflates RESIDUAL wage dispersion -- the
*  variance of wages unexplained by observables.
*
*  If the 2009 amnesty reduced monopsony power over domestic workers,
*  residual wage dispersion should FALL for domestic workers (treated)
*  relative to non-domestic workers (control).
*
*  Test: DiD on squared Mincerian residuals.
*        gamma_3 < 0  ->  supports monopsony channel.

preserve

    * ── Reload Part 1 cleaned sample ──────────────────────────────────────────
    use `fullsample', clear

    * Encode nationality for use as fixed effect
    capture confirm string variable nationality
    if !_rc {
        encode nationality, gen(nat_id)
    }
    else {
        gen nat_id = nationality
    }

    * Donut: drop 2009 for consistency with main specification
    drop if year == 2009

    * Drop observations with missing covariates
    drop if missing(age, female, ysm, education)

    display "Monopsony sample: " _N " observations (2004-2008, 2010-2013)"
    tab domestic post

    * ── Step 1: Mincerian wage equation -> residuals ───────────────────────────
    *  (A) WITHOUT legal-status controls -> captures total residual dispersion
    *  (B) WITH legal-status controls    -> purer monopsony test (removes
    *      composition shifts from irregular -> regular)

    * Spec A: without legal status
    reghdfe lnwage i.female c.age c.age_sq i.education c.ysm c.ysm_sq, ///
        absorb(year province nat_id) residuals(resid_A)

    label var resid_A "Mincerian residual (no legal-status control)"

    * Spec B: with legal status
    reghdfe lnwage i.female c.age c.age_sq i.education c.ysm c.ysm_sq i.ps_simple, ///
        absorb(year province nat_id) residuals(resid_B)

    label var resid_B "Mincerian residual (with legal-status control)"


    * ── Step 2: DiD on squared residuals ──────────────────────────────────────
    *  If gamma_3 < 0:  the amnesty compressed residual wages for domestic workers
    *               -> consistent with monopsony power being reduced.
    *
    *  Model:  e^2_i = alpha + gamma_1*Domestic + gamma_2*Post + gamma_3*(Domestic x Post) + u_i

    gen resid2_A    = resid_A^2
    gen resid2_B    = resid_B^2
    gen abs_resid_B = abs(resid_B)
    gen domestic_post = domestic * post

    label var resid2_A      "Squared residual (no status ctrl)"
    label var resid2_B      "Squared residual (with status ctrl)"
    label var abs_resid_B   "Absolute residual (with status ctrl)"
    label var domestic_post "Domestic x Post"

    * Spec A: squared residuals, no legal-status control in Mincer
    reghdfe resid2_A domestic_post domestic post, ///
        absorb(year province) cluster(province)
    estimates store monop_A

    display ""
    display "  gamma_3 (Domestic x Post) = " %7.4f _b[domestic_post] ///
           "  SE = " %7.4f _se[domestic_post] ///
           "  p = " %5.3f 2*ttail(e(df_r), abs(_b[domestic_post]/_se[domestic_post]))

    * Spec B: squared residuals, with legal-status control in Mincer
    reghdfe resid2_B domestic_post domestic post, ///
        absorb(year province) cluster(province)
    estimates store monop_B

    display ""
    display "  gamma_3 (Domestic x Post) = " %7.4f _b[domestic_post] ///
           "  SE = " %7.4f _se[domestic_post] ///
           "  p = " %5.3f 2*ttail(e(df_r), abs(_b[domestic_post]/_se[domestic_post]))

    * Spec C: absolute residuals (robust to outliers), with status ctrl
    reghdfe abs_resid_B domestic_post domestic post, ///
        absorb(year province) cluster(province)
    estimates store monop_C

    display ""
    display "  gamma_3 (Domestic x Post) = " %7.4f _b[domestic_post] ///
           "  SE = " %7.4f _se[domestic_post] ///
           "  p = " %5.3f 2*ttail(e(df_r), abs(_b[domestic_post]/_se[domestic_post]))


    * ── Step 3: Descriptive dispersion table ──────────────────────────────────

    display ""
    display "  Group                      N    Variance    SD      IQR    90-10"

    foreach d in 0 1 {
        foreach p in 0 1 {
            if `d' == 0 & `p' == 0 local cell "Non-domestic, Pre  "
            if `d' == 0 & `p' == 1 local cell "Non-domestic, Post "
            if `d' == 1 & `p' == 0 local cell "Domestic, Pre      "
            if `d' == 1 & `p' == 1 local cell "Domestic, Post     "

            quietly summarize resid_B if domestic == `d' & post == `p', detail

            local v  : display %8.4f r(Var)
            local s  : display %7.4f r(sd)
            local iq : display %7.4f (r(p75) - r(p25))
            local r  : display %7.4f (r(p90) - r(p10))
            local n  : display %6.0f r(N)

            display "  `cell'  `n'   `v'  `s'  `iq'  `r'"
        }
    }

    * Manual DiD on variance
    quietly summarize resid_B if domestic == 1 & post == 0
    local var_t_pre = r(Var)
    quietly summarize resid_B if domestic == 1 & post == 1
    local var_t_post = r(Var)
    quietly summarize resid_B if domestic == 0 & post == 0
    local var_c_pre = r(Var)
    quietly summarize resid_B if domestic == 0 & post == 1
    local var_c_post = r(Var)

    local did_var = (`var_t_post' - `var_t_pre') - (`var_c_post' - `var_c_pre')

    display ""
    display "  DiD on Variance (raw):"
    display "    Treated delta:  " %7.4f `var_t_post' " - " %7.4f `var_t_pre' " = " %7.4f (`var_t_post' - `var_t_pre')
    display "    Control delta:  " %7.4f `var_c_post' " - " %7.4f `var_c_pre' " = " %7.4f (`var_c_post' - `var_c_pre')
    display "    DiD:        " %7.4f `did_var'
    if `did_var' < 0 {
        display "    -> NEGATIVE: Consistent with monopsony (dispersion fell for treated)"
    }
    else {
        display "    -> POSITIVE or ZERO: Does not support simple monopsony prediction"
    }


    * ── Step 4: Export table ──────────────────────────────────────────────────

    esttab monop_A monop_B monop_C ///
        using "$tables/monopsony_test.tex", replace ///
        label se star(* 0.10 ** 0.05 *** 0.01) ///
        keep(domestic_post) ///
        coeflabels(domestic_post "Domestic $\times$ Post") ///
        stats(N r2, fmt(%12.0fc %6.3f) labels("Observations" "\(R^2\)")) ///
        nonotes nonumbers nomtitles ///
        prehead("\begin{table}[htbp]\centering" ///
                "\def\sym#1{\ifmmode^{#1}\else\(^{#1}\)\fi}" ///
                "\caption{Monopsony Test: Effect of Amnesty on Residual Wage Dispersion\label{tab:monopsony}}" ///
                "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}l*{3}{c}}" ///
                "\hline\hline" ///
                "\\[-6pt]") ///
        posthead("&\multicolumn{1}{c}{(1)}&\multicolumn{1}{c}{(2)}&\multicolumn{1}{c}{(3)}\\[2pt]" ///
                 "&\multicolumn{1}{c}{$\varepsilon^2$ (no status)}&\multicolumn{1}{c}{$\varepsilon^2$ (with status)}&\multicolumn{1}{c}{$|\varepsilon|$ (with status)}\\[4pt]" ///
                 "\hline") ///
        postfoot("\hline\hline" ///
                 "\end{tabular*}" ///
                 "\medskip" ///
                 "\parbox{\textwidth}{\footnotesize\textit{Notes:} Dependent variable: squared (cols~1--2) or absolute (col~3) Mincerian residuals. Standard errors clustered at province level in parentheses. Col~1: Mincer without legal-status control; cols~2--3: with legal-status control. Negative coefficient $\Rightarrow$ amnesty reduced wage dispersion among domestic workers. \sym{*}~\(p<0.10\), \sym{**}~\(p<0.05\), \sym{***}~\(p<0.01\).}" ///
                 "\end{table}")


    * ── Step 5: Figure -- Residual dispersion over time by sector ──────────────

    gen abs_resid = abs(resid_B)

    collapse (sd) sd_resid=resid_B (mean) mean_abs=abs_resid ///
             (p25) p25=resid_B (p75) p75=resid_B, ///
             by(year domestic)

    gen iqr = p75 - p25

    twoway ///
        (connected sd_resid year if domestic == 1, ///
            color("$col_cit") lpattern($lp_cit) msymbol($mk_cit) msize(medium) lwidth(medthick)) ///
        (connected sd_resid year if domestic == 0, ///
            color("$col_reg") lpattern($lp_reg) msymbol($mk_reg) msize(medium) lwidth(medthick)), ///
        xline(2009.5, lcolor(gs8) lpattern(dash) lwidth(thin)) ///
        legend(order(1 "Domestic (treated)" 2 "Non-domestic (control)") ///
            rows(1) position(6) size(small)) ///
        ytitle("SD of Mincerian residuals", size(small)) ///
        xtitle("") ///
        title("Residual wage dispersion by sector", size(medium)) ///
        $fmt_x ///
        ylabel(, angle(0) format(%4.2f) labsize(small) nogrid) ///
        $gopt

    graph export "$images/monopsony_dispersion.pdf", replace
    graph export "$images/monopsony_dispersion.png", replace width(2400)

restore



* --- Part 19: Table 13 -- Borjas-Edo Spillover Test ---
*
*  Logic (Borjas & Edo 2023, Chassamboulli & Peri 2015):
*  Under monopsony, employers depress wages partly via the outside option of
*  hiring cheaper irregular workers. Regularisation eliminates this option,
*  benefiting ALL workers in the sector -- including incumbents.
*  Under competition, the opposite: newly regularised workers increase labour
*  supply and depress incumbents' wages.
*
*  Test: DiD on log wages, restricted to already-documented workers.
*        beta > 0  ->  monopsony (incumbents gained)
*        beta < 0  ->  competition (incumbents lost)

preserve

    * ── Reload Part 1 cleaned sample ──────────────────────────────────────────
    use `fullsample', clear

    * Encode nationality for use as fixed effect
    capture confirm string variable nationality
    if !_rc {
        encode nationality, gen(nat_id)
    }
    else {
        gen nat_id = nationality
    }

    * Donut: drop 2009 for consistency with main specification
    drop if year == 2009

    * Drop observations with missing covariates
    drop if missing(age, female, ysm, education)

    * ── Restrict to already-documented workers (documented or citizens) ──────────
    keep if ps_simple == 1 | ps_simple == 2

    gen domestic_post = domestic * post
    label var domestic_post "Domestic x Post"

    display "Spillover sample (documented + citizens): " _N " observations"
    tab domestic post

    * ── Col 1: Basic DiD ──────────────────────────────────────────────────────
    reghdfe lnwage domestic_post domestic post, ///
        absorb(year province) cluster(province)
    estimates store spill_basic

    display ""
    display "  Col 1 (Basic):  beta = " %7.4f _b[domestic_post] ///
           "  SE = " %7.4f _se[domestic_post] ///
           "  p = " %5.3f 2*ttail(e(df_r), abs(_b[domestic_post]/_se[domestic_post]))

    * ── Col 2: With individual controls ───────────────────────────────────────
    reghdfe lnwage domestic_post domestic post ///
        i.female c.age c.age_sq i.education c.ysm c.ysm_sq, ///
        absorb(year province) cluster(province)
    estimates store spill_controls

    display "  Col 2 (Controls):  beta = " %7.4f _b[domestic_post] ///
           "  SE = " %7.4f _se[domestic_post] ///
           "  p = " %5.3f 2*ttail(e(df_r), abs(_b[domestic_post]/_se[domestic_post]))

    * ── Col 3: Controls + nationality FE ──────────────────────────────────────
    reghdfe lnwage domestic_post domestic post ///
        i.female c.age c.age_sq i.education c.ysm c.ysm_sq, ///
        absorb(year province nat_id) cluster(province)
    estimates store spill_natfe

    display "  Col 3 (Ctrl+Nat FE):  beta = " %7.4f _b[domestic_post] ///
           "  SE = " %7.4f _se[domestic_post] ///
           "  p = " %5.3f 2*ttail(e(df_r), abs(_b[domestic_post]/_se[domestic_post]))

    * ── Col 4: Citizens only ──────────────────────────────────────────────────
    reghdfe lnwage domestic_post domestic post ///
        i.female c.age c.age_sq i.education c.ysm c.ysm_sq ///
        if ps_simple == 1, ///
        absorb(year province nat_id) cluster(province)
    estimates store spill_citizens

    display "  Col 4 (Citizens only):  beta = " %7.4f _b[domestic_post] ///
           "  SE = " %7.4f _se[domestic_post] ///
           "  p = " %5.3f 2*ttail(e(df_r), abs(_b[domestic_post]/_se[domestic_post]))

    * ── Export table ──────────────────────────────────────────────────────────
    local dollar = char(36)
    esttab spill_basic spill_controls spill_natfe spill_citizens ///
        using "$tables/borjas_spillover.tex", replace ///
        label se star(* 0.10 ** 0.05 *** 0.01) ///
        keep(domestic_post) ///
        coeflabels(domestic_post "Domestic `dollar'\times`dollar' Post") ///
        stats(N r2, fmt(%12.0fc %6.3f) labels("Observations" "\(R^2\)")) ///
        nonotes nonumbers nomtitles ///
        prehead("\begin{table}[htbp]\centering" ///
                "\def\sym#1{\ifmmode^{#1}\else\(^{#1}\)\fi}" ///
                "\caption{Borjas-Edo Spillover Test: Effect on Already-Documented Workers\label{tab:borjas_spillover}}" ///
                "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}l*{4}{c}}" ///
                "\hline\hline" ///
                "\\[-6pt]") ///
        posthead("&\multicolumn{1}{c}{(1)}&\multicolumn{1}{c}{(2)}&\multicolumn{1}{c}{(3)}&\multicolumn{1}{c}{(4)}\\[2pt]" ///
                 "&\multicolumn{1}{c}{Basic}&\multicolumn{1}{c}{Controls}&\multicolumn{1}{c}{Controls + Nat FE}&\multicolumn{1}{c}{Citizens only}\\[4pt]" ///
                 "\hline") ///
        postfoot("\hline\hline" ///
                 "\end{tabular*}" ///
                 "\medskip" ///
                 "\parbox{\textwidth}{\footnotesize\textit{Notes:} Dependent variable: log monthly wage. Standard errors clustered at province level in parentheses. Sample: already-documented workers (documented or citizens). Col~4: citizens only. Positive coefficient `dollar'\Rightarrow`dollar' monopsony: legal incumbents gained from amnesty. Negative coefficient `dollar'\Rightarrow`dollar' competition: more regularised workers depressed incumbents' wages. \sym{*}~\(p<0.10\), \sym{**}~\(p<0.05\), \sym{***}~\(p<0.01\).}" ///
                 "\end{table}")

restore



* --- Part 20: Figure 7 -- Earnings Distribution ---

preserve
    use `fullsample', clear
    * Restrict to reasonable range for better visualization
    keep if earnings >= 200 & earnings <= 2500

    twoway ///
        (kdensity earnings if ps_simple == 1, bwidth(50) ///
            color("$col_cit") lpattern($lp_cit) lwidth(medthick)) ///
        (kdensity earnings if ps_simple == 2, bwidth(50) ///
            color("$col_reg") lpattern($lp_reg) lwidth(medthick)) ///
        (kdensity earnings if ps_simple == 3, bwidth(50) ///
            color("$col_irr") lpattern($lp_irr) lwidth(medthick)), ///
        legend(order(1 "Citizen" 2 "Documented" 3 "Undocumented") ///
            rows(1) position(6) size(small)) ///
        ytitle("Density", size(small)) ///
        xtitle("Monthly earnings ({&euro})", size(small)) ///
        title("Earnings distribution by legal status", size(medium)) ///
        ylabel(, angle(0) format(%4.3f) labsize(small) nogrid) ///
        xlabel(, labsize(small) format(%9.0fc)) ///
        $gopt

    graph export "$images\figA4_earnings_distribution.pdf", replace
    graph export "$images\figA4_earnings_distribution.png", replace width(2400)
restore



* --- Part 21: Figure 8 -- P(Undocumented) Histogram ---

preserve

    use `fullsample_analysis', clear
    keep if post == 1 & domestic == 1 & regular == 1

    * Trim outliers for cleaner graph
    quietly summarize p_irreg, detail
    local p99 = r(p99)
    drop if p_irreg > `p99'

    * Get y-axis range for text placement
    quietly summarize p_irreg
    local text_y = 3

    histogram p_irreg, ///
        bin(30) fcolor("31 119 180%60") lcolor("31 119 180") lwidth(vthin) ///
        xline(`=p_irreg_p75[1]', lcolor("165 28 48") lpattern(dash) lwidth(medthick)) ///
        title("Distribution of Predicted P(Undocumented)", size(medium)) ///
        subtitle("Among post-2009 documented domestic workers", size(small)) ///
        xtitle("Predicted P(Undocumented)", size(small)) ///
        ytitle("Density", size(small)) ///
        xlabel(, labsize(small)) ylabel(, labsize(small) grid glcolor(gs14) glpattern(dot)) ///
        graphregion(color(white) margin(small)) ///
        plotregion(lcolor(white)) ///
        text(`text_y' `=p_irreg_p75[1]+0.01' "P75 threshold", placement(e) size(small) color("165 28 48"))
    graph export "$images/p_irreg_histogram.png", replace width(2400)
    graph export "$images/p_irreg_histogram.pdf", replace

restore



* --- Part 22: Figure 10 -- Residualized Pre-trends ---

* Analysis colour palette (locals for graph code)
local col_treat   "31 119 180"
local col_ctrl    "165 28 48"
local col_shade_t "31 119 180%20"
local col_shade_c "165 28 48%20"

preserve

quietly reghdfe lnwage i.female age age2 i.education ysm, ///
    absorb(province) residuals(lnwage_resid)

collapse (mean) mean_resid=lnwage_resid (sd) sd_resid=lnwage_resid ///
    (count) n=lnwage_resid, by(year domestic)
gen ci_lo = mean_resid - 1.96 * sd_resid / sqrt(n)
gen ci_hi = mean_resid + 1.96 * sd_resid / sqrt(n)

twoway (rarea ci_lo ci_hi year if domestic == 1, ///
            fcolor("`col_shade_t'") lwidth(none)) ///
       (rarea ci_lo ci_hi year if domestic == 0, ///
            fcolor("`col_shade_c'") lwidth(none)) ///
       (connected mean_resid year if domestic == 1, ///
            lcolor("`col_treat'") mcolor("`col_treat'") ///
            msymbol(circle) msize(medlarge) lwidth(medthick) lpattern(solid)) ///
       (connected mean_resid year if domestic == 0, ///
            lcolor("`col_ctrl'") mcolor("`col_ctrl'") ///
            msymbol(square) msize(medlarge) lwidth(medthick) lpattern(solid)), ///
       xline(2009.5, lpattern(dash) lcolor(gs6) lwidth(thin)) ///
       text(`=-0.3' 2009.7 "Amnesty", placement(e) size(small) color(gs6)) ///
       legend(order(3 "Domestic (Treatment)" 4 "Non-domestic (Control)") ///
              rows(1) pos(6) region(lcolor(white)) size(small)) ///
       title("Residualized Mean Log Wages by Sector", size(medium)) ///
       subtitle("Net of gender, age, education, YSM, and province FE", size(small)) ///
       xtitle("Year", size(small)) ytitle("Mean residualized log wage", size(small)) ///
       xlabel(2004(1)2013, labsize(small) angle(0)) ///
       ylabel(, labsize(small) grid glcolor(gs14) glpattern(dot)) ///
       graphregion(color(white) margin(small)) ///
       plotregion(lcolor(white))
graph export "$images/pretrends_residualized.png", replace width(2400)
graph export "$images/pretrends_residualized.pdf", replace

restore



* --- Part 23: Recession Falsification -- Placebo on Citizens & Documented ---
*
*  Logic:
*  The 2009 amnesty regularised IRREGULAR domestic workers. If the DiD effect
*  (Domestic x Post) is driven by the amnesty, it should NOT appear among
*  workers who were already regular or citizens -- they could not benefit.
*  If instead the effect reflects the asymmetric recession impact across
*  sectors, it should appear in ALL groups, including citizens.
*
*  Test:  Run the SAME DiD specification on three samples:
*         (a) Main analysis sample        -> the actual effect
*         (b) Documented immigrants only     -> recession placebo (weaker: some
*             post-2009 regulars may be amnesty beneficiaries)
*         (c) Citizens only               -> cleanest recession placebo
*
*  Result:  If (c) ≈ 0 and (a) >> 0  -> amnesty, not recession
*           If (c) ≈ (a)             -> recession confound

preserve

    * ── Reload Part 1 cleaned sample ────────────────────────────────────────
    use `fullsample', clear

    * Encode nationality
    capture confirm string variable nationality
    if !_rc {
        encode nationality, gen(nat_id)
    }
    else {
        gen nat_id = nationality
    }

    * Donut: drop 2009
    drop if year == 2009

    * Drop missing covariates
    drop if missing(age, female, ysm, education)

    gen domestic_post = domestic * post
    label var domestic_post "Domestic x Post"


    * ── (a) Main effect: full sample ────────────────────────────────────────
    reghdfe lnwage domestic_post domestic post ///
        i.female c.age c.age_sq i.education c.ysm c.ysm_sq, ///
        absorb(year province nat_id) cluster(province)
    estimates store rc_main

    local b_main  : display %7.4f _b[domestic_post]
    local se_main : display %7.4f _se[domestic_post]


    * ── (b) Placebo: regular immigrants (ps_simple == 2) ────────────────────
    reghdfe lnwage domestic_post domestic post ///
        i.female c.age c.age_sq i.education c.ysm c.ysm_sq ///
        if ps_simple == 2, ///
        absorb(year province nat_id) cluster(province)
    estimates store rc_regular

    local b_reg  : display %7.4f _b[domestic_post]
    local se_reg : display %7.4f _se[domestic_post]


    * ── (c) Placebo: citizens only (ps_simple == 1) ─────────────────────────
    reghdfe lnwage domestic_post domestic post ///
        i.female c.age c.age_sq i.education c.ysm c.ysm_sq ///
        if ps_simple == 1, ///
        absorb(year province nat_id) cluster(province)
    estimates store rc_citizen

    local b_cit  : display %7.4f _b[domestic_post]
    local se_cit : display %7.4f _se[domestic_post]


    * ── (d) Placebo: irregulars only (ps_simple == 3) ───────────────────────
    *  This is where the amnesty effect should concentrate
    reghdfe lnwage domestic_post domestic post ///
        i.female c.age c.age_sq i.education c.ysm c.ysm_sq ///
        if ps_simple == 3, ///
        absorb(year province nat_id) cluster(province)
    estimates store rc_irreg


    * ── Display summary ─────────────────────────────────────────────────────
    display _n "=== Recession Falsification Test ==="
    display    "────────────────────────────────────────────────"
    display    "  Sample                 Domestic x Post    SE"
    display    "────────────────────────────────────────────────"
    display    "  (a) Full sample       `b_main'       `se_main'"
    display    "  (b) Documented only      `b_reg'       `se_reg'"
    display    "  (c) Citizens only     `b_cit'       `se_cit'"
    display    "────────────────────────────────────────────────"
    display    "  If (c) ≈ 0:  effect is amnesty, not recession"
    display    "  If (c) ≈ (a): effect may be recession-driven"


    * ── Export table ────────────────────────────────────────────────────────
    local dollar = char(36)
    esttab rc_main rc_regular rc_citizen rc_irreg ///
        using "$tables/recession_falsification.tex", replace ///
        label se star(* 0.10 ** 0.05 *** 0.01) ///
        keep(domestic_post) ///
        coeflabels(domestic_post "Domestic `dollar'\times`dollar' Post") ///
        stats(N r2, fmt(%12.0fc %6.3f) labels("Observations" "\(R^2\)")) ///
        nonotes nonumbers nomtitles ///
        prehead("\begin{table}[htbp]\centering" ///
                "\def\sym#1{\ifmmode^{#1}\else\(^{#1}\)\fi}" ///
                "\caption{Recession Falsification: Placebo on Non-Amnesty-Eligible Groups\label{tab:recession}}" ///
                "\begin{tabular*}{\textwidth}{@{\extracolsep{\fill}}l*{4}{c}}" ///
                "\hline\hline" ///
                "\\[-6pt]") ///
        posthead("&\multicolumn{1}{c}{(1)}&\multicolumn{1}{c}{(2)}&\multicolumn{1}{c}{(3)}&\multicolumn{1}{c}{(4)}\\[2pt]" ///
                 "&\multicolumn{1}{c}{Full sample}&\multicolumn{1}{c}{Documented only}&\multicolumn{1}{c}{Citizens only}&\multicolumn{1}{c}{Undocumented only}\\[4pt]" ///
                 "\hline") ///
        postfoot("\hline\hline" ///
                 "\end{tabular*}" ///
                 "\medskip" ///
                 "\parbox{\textwidth}{\footnotesize\textit{Notes:} Dependent variable: log monthly wage. Standard errors clustered at province level in parentheses. All specifications include individual controls, year, province, and nationality FE. 2009 excluded (donut). Col~1: all workers. Col~2: documented permit holders. Col~3: Italian citizens. Col~4: undocumented workers (where the amnesty effect should concentrate). A significant effect in cols~2--3 would suggest recession confounding. \sym{*}~\(p<0.10\), \sym{**}~\(p<0.05\), \sym{***}~\(p<0.01\).}" ///
                 "\end{table}")


    * ── Event study on citizens ─────────────────────────────────────────────
    *  Visually confirms no sector-specific differential trends among citizens

    forvalues y = 2004/2013 {
        cap drop dom_`y'
        gen dom_`y' = domestic * (year == `y')
    }
    drop dom_2009

    * Citizens event study
    reghdfe lnwage dom_2004 dom_2005 dom_2006 dom_2007 dom_2008 ///
        dom_2010 dom_2011 dom_2012 dom_2013 ///
        domestic i.female c.age c.age_sq i.education c.ysm c.ysm_sq ///
        if ps_simple == 1, ///
        absorb(year province nat_id) cluster(province)
    estimates store es_citizen

    * Full-sample event study (for comparison)
    reghdfe lnwage dom_2004 dom_2005 dom_2006 dom_2007 dom_2008 ///
        dom_2010 dom_2011 dom_2012 dom_2013 ///
        domestic i.female c.age c.age_sq i.education c.ysm c.ysm_sq, ///
        absorb(year province nat_id) cluster(province)
    estimates store es_full


    * ── Combined event study plot ───────────────────────────────────────────
    *  Overlays the main effect (blue) and the citizen placebo (red)
    coefplot (es_full, keep(dom_*) label("Full sample") ///
                  mcolor("31 119 180") ciopts(lcolor("31 119 180") lwidth(medthick)) ///
                  msymbol(circle) msize(medlarge)) ///
             (es_citizen, keep(dom_*) label("Citizens only (placebo)") ///
                  mcolor("165 28 48") ciopts(lcolor("165 28 48") lwidth(medthick)) ///
                  msymbol(square) msize(medlarge)), ///
        vertical yline(0, lcolor(gs10) lpattern(solid) lwidth(thin)) ///
        xline(5.5, lpattern(dash) lcolor(gs6) lwidth(thin)) ///
        title("Recession Falsification: Full Sample vs Citizens Placebo", size(medium)) ///
        subtitle("Reference year: 2009 (excluded)", size(small)) ///
        xtitle("Year", size(small)) ///
        ytitle("Coefficient on Domestic x Year", size(small)) ///
        xlabel(1 "2004" 2 "2005" 3 "2006" 4 "2007" 5 "2008" ///
               6 "2010" 7 "2011" 8 "2012" 9 "2013", labsize(small)) ///
        ylabel(, labsize(small) grid glcolor(gs14) glpattern(dot)) ///
        legend(rows(1) pos(6) region(lcolor(white)) size(small)) ///
        graphregion(color(white) margin(small)) ///
        plotregion(lcolor(white))

    graph export "$images/recession_falsification_es.pdf", replace
    graph export "$images/recession_falsification_es.png", replace width(2400)


    * ── Citizens-only event study (standalone) ──────────────────────────────
    coefplot es_citizen, keep(dom_*) vertical ///
        yline(0, lcolor(gs10) lpattern(solid) lwidth(thin)) ///
        xline(5.5, lpattern(dash) lcolor(gs6) lwidth(thin)) ///
        ciopts(lcolor("165 28 48") lwidth(medthick)) ///
        mcolor("165 28 48") msymbol(square) msize(medlarge) ///
        title("Event Study: Citizens Only (Recession Placebo)", size(medium)) ///
        subtitle("Reference year: 2009 -- should show no effect", size(small)) ///
        xtitle("Year", size(small)) ///
        ytitle("Coefficient on Domestic x Year", size(small)) ///
        xlabel(1 "2004" 2 "2005" 3 "2006" 4 "2007" 5 "2008" ///
               6 "2010" 7 "2011" 8 "2012" 9 "2013", labsize(small)) ///
        ylabel(, labsize(small) grid glcolor(gs14) glpattern(dot)) ///
        graphregion(color(white) margin(small)) ///
        plotregion(lcolor(white))

    graph export "$images/event_study_citizens_placebo.pdf", replace
    graph export "$images/event_study_citizens_placebo.png", replace width(2400)

restore



* --- Part 24: Summary & Save ---

save "$data\amnesty_2009_analysis_data.dta", replace

log close
