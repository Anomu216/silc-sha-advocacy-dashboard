/*******************************************************************************
    SILC HEALTH INSURANCE ADVOCACY STUDY — CHAPTER 4 MASTER ANALYSIS SCRIPT
    Thesis: Effect of Community-Based Advocacy Through Savings and Internal
            Lending Communities on Social Health Authority Enrollment in
            Kisumu, Siaya and Vihiga Counties, Kenya
    Analyst: Arnold Muhinji
    Stata Compatibility: Stata 15+

    PURPOSE:
    Streamlined, reproducible analysis pipeline that:
      1. Builds one master longitudinal dataset (SILC_Master_Analysis.dta)
      2. Audits participant flow & reconciles denominators (N=315 / 311 / 314)
      3. Exports publication-ready Chapter 4 tables (Tables 4.1–4.9) to Excel
         via putexcel (Chapter4_Thesis_Tables.xlsx)
      4. Generates Figures 4.1 and 4.2 (.png and .pdf)
      5. Saves a complete audit log (SILC_Chapter4_Full_Analysis.log)

    REQUIRED INPUT FILES (in working directory):
      - Sociodemographics.xlsx
      - Hospitalization_and_health_insurance_baseline.xlsx
      - Hospitalization_and_health_insurance_midline.xlsx
      - Hospitalization_and_health_insurance_endline.xlsx
      - SHA Knowledge.xlsx
      - Intervention_Experience_Endline.xlsx

    *** USER INSTRUCTION: UPDATE THE DIRECTORY PATH BELOW BEFORE RUNNING ***
*******************************************************************************/

version 15
clear all
set more off
capture log close

* >>> CHANGE THIS PATH TO YOUR LOCAL DATA FOLDER <<<
global workdir "C:\Users\arnold.muhinji\Documents\SILC PROJECT"
cd "$workdir"

log using "SILC_Chapter4_Full_Analysis.log", text replace

*-------------------------------------------------------------------------------
* 0. CONDITIONAL PACKAGE CHECK & NATIVE SMD HELPER (NO EXTERNAL DEPENDENCY)
*-------------------------------------------------------------------------------
foreach pkg in boottest table1 {
    capture which `pkg'
    if _rc {
        display as text "Package `pkg' not found. Installing from SSC..."
        ssc install `pkg', replace
    }
    else {
        display as text "Package `pkg' is already installed — skipping."
    }
}

* Native Mata/Stata helper for binary & multi-category SMDs (Yang & Dalton, 2012)
mata:
void _cat_smd(string scalar matname)
{
    real matrix C, Si, Sc, S
    real colvector c0, c1, p0, p1, d
    real scalar k, smd

    C  = st_matrix(matname)
    c0 = C[., 1]
    c1 = C[., 2]
    k  = rows(C)

    if (k < 2) {
        st_numscalar("__tmp_smd", .)
        return
    }

    p0 = c0 / sum(c0)
    p1 = c1 / sum(c1)

    p0 = p0[1..(k-1)]
    p1 = p1[1..(k-1)]
    d  = p1 - p0

    Si = diag(p1) - p1 * p1'
    Sc = diag(p0) - p0 * p0'
    S  = (Si + Sc) / 2

    smd = sqrt(d' * invsym(S) * d)
    st_numscalar("__tmp_smd", smd)
}
end

capture program drop calc_cat_smd
program define calc_cat_smd, rclass
    syntax varname [if] [in], by(varname)
    marksample touse
    quietly tab `varlist' `by' if `touse', matcell(C)
    mata: _cat_smd("C")
    return scalar smd = scalar(__tmp_smd)
end

global outxls "Chapter4_Thesis_Tables.xlsx"


*===============================================================================
* DATA PREPARATION: BUILD SINGLE MASTER LONGITUDINAL DATASET
*===============================================================================

* --- A. Import and clean baseline sociodemographics ---
import excel "Sociodemographics.xlsx", firstrow clear
isid study_id

foreach v of varlist _all {
    capture confirm string variable `v'
    if !_rc replace `v' = strtrim(itrim(`v'))
}

foreach v in study_arm county sub_county silc_group sex ///
             education_level marital_status occupation ///
             monthly_income residence_type {
    replace `v' = lower(`v')
}

gen byte intervention = (study_arm == "intervention")
label define arm_lbl 0 "Control" 1 "Intervention"
label values intervention arm_lbl
egen subcounty_id = group(sub_county)

gen byte education4 = .
replace education4 = 0 if education_level == "none"
replace education4 = 1 if education_level == "primary level"
replace education4 = 2 if education_level == "secondary level"
replace education4 = 3 if inlist(education_level, ///
    "college certificate/diploma", "bachelor's degree")
label define edu4_lbl 0 "None" 1 "Primary" 2 "Secondary" 3 "Tertiary"
label values education4 edu4_lbl

foreach v in sex marital_status occupation monthly_income residence_type study_arm {
    encode `v', gen(`v'_n)
}
fvset base 1 sex_n               // Female (ref)
fvset base 0 education4          // None (ref)
fvset base 2 marital_status_n    // Monogamous married (ref)
fvset base 2 occupation_n        // Farmer (ref)
fvset base 3 monthly_income_n    // Below 10,000 (ref)
fvset base 1 residence_type_n    // Rural (ref)
fvset base 1 study_arm_n         // Control (ref)

tempfile master
save `master'

* --- B. Import & merge baseline, midline, and endline SHA outcomes & barriers ---
foreach w in baseline midline endline {
    local tag = substr("`w'", 1, 1)
    import excel "Hospitalization_and_health_insurance_`w'.xlsx", firstrow clear
    isid study_id
    keep study_id sha_enrolled sha_premium_paid no_sha_reason premium_barrier

    capture confirm string variable study_id
    if !_rc replace study_id = strtrim(itrim(study_id))

    foreach v in sha_enrolled sha_premium_paid no_sha_reason premium_barrier {
        capture confirm string variable `v'
        if !_rc replace `v' = strtrim(itrim(`v'))
    }
    replace sha_enrolled     = lower(sha_enrolled)
    replace sha_premium_paid = lower(sha_premium_paid)

    gen byte enrolled_`tag' = .
    replace enrolled_`tag' = 1 if sha_enrolled == "yes"
    replace enrolled_`tag' = 0 if sha_enrolled == "no"

    gen byte regpaid_`tag' = .
    replace regpaid_`tag' = 0 if sha_enrolled == "no"
    replace regpaid_`tag' = 0 if sha_enrolled == "yes" & sha_premium_paid == "no"
    replace regpaid_`tag' = 1 if sha_enrolled == "yes" & sha_premium_paid == "yes"

    gen byte surveyed_`tag' = !missing(enrolled_`tag')

    rename (sha_enrolled sha_premium_paid no_sha_reason premium_barrier) ///
           (sha_enr_`tag' sha_paid_`tag' no_sha_reason_`tag' prem_barrier_`tag')

    tempfile wave_`tag'
    save `wave_`tag''

    use `master', clear
    merge 1:1 study_id using `wave_`tag'', nogen
    replace surveyed_`tag' = 0 if missing(surveyed_`tag')
    save `master', replace
}

* --- C. Import, score, and merge baseline SHA Knowledge (7 items) ---
import excel "SHA Knowledge.xlsx", firstrow clear
isid study_id
capture confirm string variable study_id
if !_rc replace study_id = strtrim(itrim(study_id))

gen byte know_eligibility = (sha_eligibility == "every_kenyan")
gen byte know_late_contrib = (sha_late_contribution_consequenc == "not_access_benefits")
gen byte know_rationale = (sha_registration_rationale == "to_increase_access_to_healthcare")
gen byte know_dependants = (sha_eligible_dependants == "the_registered_person_and_eligible_dependants")
gen byte know_financing = (sha_financing == "through_member_contributions_pooled_together")

gen byte know_reg_req = ///
    strpos(" " + sha_registration_requirements + " ", " nationalID ") > 0 & ///
    strpos(" " + sha_registration_requirements + " ", " birthCertificate ") > 0 & ///
    strpos(" " + sha_registration_requirements + " ", " phone_number ") > 0 & ///
    strpos(" " + sha_registration_requirements + " ", " bank_statement ") == 0 & ///
    strpos(" " + sha_registration_requirements + " ", " dont_know ") == 0

gen byte know_reg_chan = ///
    strpos(" " + where_can_one_register_sha + " ", " through_ussd_self-registration ") > 0 & ///
    strpos(" " + where_can_one_register_sha + " ", " through_sha_online_platform ") > 0 & ///
    strpos(" " + where_can_one_register_sha + " ", " through_an_authorized_sha_agent ") > 0 & ///
    strpos(" " + where_can_one_register_sha + " ", " at_a_commercial_bank ") == 0 & ///
    strpos(" " + where_can_one_register_sha + " ", " dont_know ") == 0

egen sha_knowledge_score = rowtotal(know_eligibility know_reg_req know_reg_chan ///
    know_late_contrib know_rationale know_dependants know_financing)
assert inrange(sha_knowledge_score, 0, 7)

keep study_id know_* sha_knowledge_score
tempfile know
save `know'

use `master', clear
merge 1:1 study_id using `know', assert(match) nogen
save `master', replace

* --- D. Import and merge endline Intervention Experience (Intervention arm) ---
import excel "Intervention_Experience_Endline.xlsx", firstrow clear
isid study_id
capture confirm string variable study_id
if !_rc replace study_id = strtrim(itrim(study_id))

keep study_id receivedSMS informedSHAThroughGroup CommunityLedMeasures ///
     effectiveMeasures satisfiedWithFriendlinessOfSMS ///
     satisfiedHelpfulnessOfSMS howFrequentMessages ///
     groupSHASatisfaction satisfiedInformationSHA

foreach v of varlist receivedSMS informedSHAThroughGroup CommunityLedMeasures ///
                     effectiveMeasures satisfiedWithFriendlinessOfSMS ///
                     satisfiedHelpfulnessOfSMS howFrequentMessages ///
                     groupSHASatisfaction satisfiedInformationSHA {
    capture confirm string variable `v'
    if !_rc replace `v' = lower(strtrim(itrim(`v')))
}
tempfile exp
save `exp'

use `master', clear
merge 1:1 study_id using `exp', gen(_merge_exp)
tab _merge_exp
assert _merge_exp != 2

bysort silc_group: assert intervention == intervention[1]
isid study_id
save "SILC_Master_Analysis.dta", replace


*===============================================================================
* SECTION 1: PARTICIPANT FLOW & DENOMINATOR AUDIT
*===============================================================================
display as result _n "=== SECTION 1: PARTICIPANT FLOW & DENOMINATOR AUDIT ==="
use "SILC_Master_Analysis.dta", clear

assert _N == 315
egen tag_sub = tag(sub_county)
egen tag_grp = tag(silc_group)
quietly count if tag_sub == 1
display "Total sub-county clusters (G): " r(N)
quietly count if tag_grp == 1
display "Total SILC groups: " r(N)

foreach w in b m e {
    display _n "Surveyed at wave (`w') by arm:"
    tab study_arm surveyed_`w', row
}

display _n "Participant(s) lost to follow-up at endline (reconciling Control 161 vs 160):"
list study_id study_arm county sub_county silc_group enrolled_b regpaid_b ///
    if surveyed_e == 0, noobs

display _n "Participant(s) who missed midline but were retained at endline:"
list study_id study_arm county sub_county enrolled_b enrolled_e ///
    if surveyed_m == 0 & surveyed_e == 1, noobs


*===============================================================================
* SECTION 2: TABLE 4.1 — BASELINE SOCIODEMOGRAPHICS & BALANCE (WITH SMDs)
* (Template if re-adding a note later:
*    putexcel A`row' = "Note: ..."
*    putexcel A`row':F`row', merge txtwrap italic)
*===============================================================================
display as result _n "=== SECTION 2: TABLE 4.1 — BASELINE BALANCE (SMDs + P-VALUES) ==="
use "SILC_Master_Analysis.dta", clear

table1, by(study_arm) ///
    vars(age conts %4.1f \ sex cat \ education_level cat \ marital_status cat \ ///
         occupation cat \ monthly_income cat \ residence_type cat \ household_adults conts %4.1f) test

putexcel set "$outxls", sheet("Table_4_1_Baseline", replace) replace
putexcel A1 = "Table 4.1: Baseline Sociodemographic Characteristics and Covariate Balance (N = 315)"
putexcel A1:F1, merge txtwrap bold font(Calibri, 11)

putexcel A2 = "Characteristic" B2 = "Control (n=161)" C2 = "Intervention (n=154)" ///
         D2 = "Overall (N=315)" E2 = "p-value" F2 = "SMD"
putexcel A2:F2, bold
putexcel A2:F2, border(top, medium)
putexcel A2:F2, border(bottom, thin)

local row = 3

* Continuous variables (pooled-SD SMD)
foreach v in age household_adults {
    local lbl = cond("`v'"=="age", "Age (years), median (IQR)", "Household adults, median (IQR)")
    quietly summarize `v' if intervention == 0, detail
    local c_str = string(r(p50), "%4.1f") + " (" + string(r(p25), "%4.1f") + ", " + string(r(p75), "%4.1f") + ")"
    quietly summarize `v' if intervention == 1, detail
    local i_str = string(r(p50), "%4.1f") + " (" + string(r(p25), "%4.1f") + ", " + string(r(p75), "%4.1f") + ")"
    quietly summarize `v', detail
    local o_str = string(r(p50), "%4.1f") + " (" + string(r(p25), "%4.1f") + ", " + string(r(p75), "%4.1f") + ")"

    quietly ranksum `v', by(intervention)
    local pval = 2 * normal(-abs(r(z)))
    local p_str = cond(`pval'<0.001, "<0.001", string(`pval', "%5.3f"))

    quietly summarize `v' if intervention == 1
    scalar m1 = r(mean)
    scalar v1 = r(Var)
    quietly summarize `v' if intervention == 0
    local smd_str = string(abs((m1 - r(mean)) / sqrt((v1 + r(Var))/2)), "%5.3f")

    putexcel A`row' = "`lbl'" B`row' = "`c_str'" C`row' = "`i_str'" ///
             D`row' = "`o_str'" E`row' = "`p_str'" F`row' = "`smd_str'"
    local ++row
}

* Categorical variables (native Yang & Dalton multivariate SMD)
foreach v in sex_n education4 marital_status_n occupation_n monthly_income_n residence_type_n {
    local vtitle = "`v'"
    if "`v'" == "sex_n"            local vtitle "Sex"
    if "`v'" == "education4"       local vtitle "Education level"
    if "`v'" == "marital_status_n" local vtitle "Marital status"
    if "`v'" == "occupation_n"     local vtitle "Occupation"
    if "`v'" == "monthly_income_n" local vtitle "Monthly income (KSh)"
    if "`v'" == "residence_type_n" local vtitle "Residence type"

    quietly tab `v' intervention, chi2
    local p_str = cond(r(p)<0.001, "<0.001", string(r(p), "%5.3f"))

    calc_cat_smd `v', by(intervention)
    local smd_str = string(r(smd), "%5.3f")

    putexcel A`row' = "`vtitle'" E`row' = "`p_str'" F`row' = "`smd_str'"
    putexcel A`row':F`row', bold
    local ++row

    levelsof `v', local(lvls)
    foreach l of local lvls {
        local llbl : label (`v') `l'
        quietly count if `v' == `l' & intervention == 0
        local cn = r(N)
        local c_str = string(`cn') + " (" + string(100*`cn'/161, "%4.1f") + "%)"
        quietly count if `v' == `l' & intervention == 1
        local in = r(N)
        local i_str = string(`in') + " (" + string(100*`in'/154, "%4.1f") + "%)"
        quietly count if `v' == `l'
        local on = r(N)
        local o_str = string(`on') + " (" + string(100*`on'/315, "%4.1f") + "%)"

        putexcel A`row' = "   `llbl'" B`row' = "`c_str'" C`row' = "`i_str'" D`row' = "`o_str'"
        local ++row
    }
}
local lastrow = `row' - 1
putexcel A`lastrow':F`lastrow', border(bottom, medium)


*===============================================================================
* SECTION 3: TABLE 4.2 & FIGURES 4.1–4.2 — ENROLLMENT VS. COMBINED PAYMENT
*===============================================================================
display as result _n "=== SECTION 3: TABLE 4.2 & FIGURES 4.1–4.2 ==="
use "SILC_Master_Analysis.dta", clear

putexcel set "$outxls", sheet("Table_4_2_Trends", replace) modify
putexcel A1 = "Table 4.2: SHA Enrollment and Combined Registration-and-Payment Status Across Study Waves"
putexcel A1:E1, merge txtwrap bold font(Calibri, 11)

putexcel A2 = "Study Arm" B2 = "Outcome Measure" C2 = "Baseline" D2 = "Midline" E2 = "Endline"
putexcel A2:E2, bold
putexcel A2:E2, border(top, medium)
putexcel A2:E2, border(bottom, thin)

local row = 3
foreach grp in overall control intervention {
    local cond = cond("`grp'"=="overall", "1", ///
                 cond("`grp'"=="control", "intervention==0", "intervention==1"))
    local glbl = cond("`grp'"=="overall", "Overall (N=315)", ///
                 cond("`grp'"=="control", "Control (N=161)", "Intervention (N=154)"))

    foreach w in b m e {
        quietly count if `cond' & surveyed_`w' == 1
        local n_`w' = r(N)
    }
    putexcel A`row' = "`glbl'" B`row' = "Participants surveyed, n" ///
             C`row' = `n_b' D`row' = `n_m' E`row' = `n_e'
    local ++row

    foreach w in b m e {
        quietly count if `cond' & enrolled_`w' == 1
        local en_`w' = string(r(N)) + " (" + string(100*r(N)/`n_`w'', "%4.1f") + "%)"
    }
    putexcel B`row' = "SHA enrolled (registered), n (%)" ///
             C`row' = "`en_b'" D`row' = "`en_m'" E`row' = "`en_e'"
    local ++row

    foreach w in b m e {
        quietly count if `cond' & regpaid_`w' == 1
        local rp_`w' = string(r(N)) + " (" + string(100*r(N)/`n_`w'', "%4.1f") + "%)"
    }
    putexcel B`row' = "Registered and paid premiums, n (%)" ///
             C`row' = "`rp_b'" D`row' = "`rp_m'" E`row' = "`rp_e'"
    local ++row
}
local lastrow = `row' - 1
putexcel A`lastrow':E`lastrow', border(bottom, medium)

* Figures 4.1 & 4.2
preserve
collapse (mean) enrolled_b enrolled_m enrolled_e regpaid_b regpaid_m regpaid_e, by(intervention)
foreach v of varlist enrolled_* regpaid_* {
    replace `v' = `v' * 100
}
reshape long enrolled_ regpaid_, i(intervention) j(w) string
gen byte wave_order = cond(w=="b", 1, cond(w=="m", 2, 3))
sort intervention wave_order
gen str8 enr_lbl = string(enrolled_, "%4.1f") + "%"
gen str8 pay_lbl = string(regpaid_,  "%4.1f") + "%"

twoway ///
    (connected enrolled_ wave_order if intervention==0, sort lpattern(solid) msymbol(O) ///
        mlabel(enr_lbl) mlabposition(12) mlabsize(small)) ///
    (connected enrolled_ wave_order if intervention==1, sort lpattern(dash) msymbol(D) ///
        mlabel(enr_lbl) mlabposition(6) mlabsize(small)), ///
    xlabel(1 "Baseline" 2 "Midline" 3 "Endline") ///
    ylabel(0(20)100, angle(horizontal) format(%3.0f)) yscale(range(0 100)) ///
    ytitle("SHA Enrollment (%)") xtitle("Study Wave") ///
    legend(order(1 "Control" 2 "Intervention") rows(1)) ///
    graphregion(color(white)) plotregion(color(white))
graph export "Figure_4_1_SHA_Enrollment_Trends.png", width(2400) replace
graph export "Figure_4_1_SHA_Enrollment_Trends.pdf", replace

twoway ///
    (connected regpaid_ wave_order if intervention==0, sort lpattern(solid) msymbol(O) ///
        mlabel(pay_lbl) mlabposition(12) mlabsize(small)) ///
    (connected regpaid_ wave_order if intervention==1, sort lpattern(dash) msymbol(D) ///
        mlabel(pay_lbl) mlabposition(6) mlabsize(small)), ///
    xlabel(1 "Baseline" 2 "Midline" 3 "Endline") ///
    ylabel(0(10)40, angle(horizontal) format(%3.0f)) yscale(range(0 40)) ///
    ytitle("Registered and Paid (%)") xtitle("Study Wave") ///
    legend(order(1 "Control" 2 "Intervention") rows(1)) ///
    graphregion(color(white)) plotregion(color(white))
graph export "Figure_4_2_SHA_Registration_Payment_Trends.png", width(2400) replace
graph export "Figure_4_2_SHA_Registration_Payment_Trends.pdf", replace
restore


*===============================================================================
* SECTION 4: TABLE 4.3 — REASONS FOR NON-ENROLLMENT & NON-PAYMENT
*===============================================================================
display as result _n "=== SECTION 4: TABLE 4.3 — BARRIERS TO ENROLLMENT & PAYMENT ==="
use "SILC_Master_Analysis.dta", clear

foreach w in b m e {
    display _n "--- Wave (`w') Non-enrollment reasons (enrolled_`w' == 0) ---"
    tab no_sha_reason_`w' if enrolled_`w' == 0, missing
    display _n "--- Wave (`w') Non-payment reasons (enrolled_`w' == 1 & regpaid_`w' == 0) ---"
    tab prem_barrier_`w' if enrolled_`w' == 1 & regpaid_`w' == 0, missing
}

putexcel set "$outxls", sheet("Table_4_3_Barriers", replace) modify
putexcel A1 = "Table 4.3: Principal Reasons for Non-Enrollment and Non-Payment Across Study Waves"
putexcel A1:D1, merge txtwrap bold font(Calibri, 11)

putexcel A2 = "Sub-table / Reason Category" B2 = "Baseline, n (%)" C2 = "Midline, n (%)" D2 = "Endline, n (%)"
putexcel A2:D2, bold
putexcel A2:D2, border(top, medium)
putexcel A2:D2, border(bottom, thin)

local row = 3
putexcel A`row' = "Panel A: Reasons for Non-Enrollment (Denominator: Unenrolled Participants)"
putexcel A`row':D`row', merge txtwrap bold
local ++row

foreach w in b m e {
    quietly count if enrolled_`w' == 0
    local denomA_`w' = r(N)
}
levelsof no_sha_reason_b if enrolled_b == 0, local(reasonsA)
foreach r of local reasonsA {
    foreach w in b m e {
        quietly count if enrolled_`w' == 0 & no_sha_reason_`w' == "`r'"
        local cell_`w' = string(r(N)) + " (" + string(100*r(N)/`denomA_`w'', "%4.1f") + "%)"
    }
    putexcel A`row' = "`r'" B`row' = "`cell_b'" C`row' = "`cell_m'" D`row' = "`cell_e'"
    local ++row
}
putexcel A`row' = "Total not enrolled (Denominator)" ///
         B`row' = "`denomA_b' (100.0%)" C`row' = "`denomA_m' (100.0%)" D`row' = "`denomA_e' (100.0%)"
putexcel A`row':D`row', bold
putexcel A`row':D`row', border(bottom, thin)
local row = `row' + 2

putexcel A`row' = "Panel B: Reasons for Non-Payment Among Enrolled Non-Payers"
putexcel A`row':D`row', merge txtwrap bold
local ++row

foreach w in b m e {
    quietly count if enrolled_`w' == 1 & regpaid_`w' == 0
    local denomB_`w' = r(N)
}
levelsof prem_barrier_e if enrolled_e == 1 & regpaid_e == 0, local(reasonsB)
foreach r of local reasonsB {
    foreach w in b m e {
        quietly count if enrolled_`w' == 1 & regpaid_`w' == 0 & prem_barrier_`w' == "`r'"
        local cell_`w' = string(r(N)) + " (" + string(100*r(N)/`denomB_`w'', "%4.1f") + "%)"
    }
    putexcel A`row' = "`r'" B`row' = "`cell_b'" C`row' = "`cell_m'" D`row' = "`cell_e'"
    local ++row
}
putexcel A`row' = "Total enrolled but not paid (Denominator)" ///
         B`row' = "`denomB_b' (100.0%)" C`row' = "`denomB_m' (100.0%)" D`row' = "`denomB_e' (100.0%)"
putexcel A`row':D`row', bold
putexcel A`row':D`row', border(bottom, medium)


*===============================================================================
* SECTION 5: TABLE 4.4 — PRIMARY DiD MODELS & COVARIATE-ADJUSTED SENSITIVITY
*===============================================================================
display as result _n "=== SECTION 5: TABLE 4.4 — DiD & SENSITIVITY ANALYSES ==="
use "SILC_Master_Analysis.dta", clear

keep if !missing(enrolled_b, enrolled_e)
assert _N == 314

keep study_id intervention subcounty_id age marital_status_n occupation_n ///
     residence_type_n enrolled_b enrolled_e regpaid_b regpaid_e

reshape long enrolled_ regpaid_, i(study_id) j(w) string
rename (enrolled_ regpaid_) (enrolled regpaid)
gen byte post = (w == "e")
isid study_id post

putexcel set "$outxls", sheet("Table_4_4_DiD", replace) modify
putexcel A1 = "Table 4.4: Difference-in-Differences (DiD) Estimates and Covariate-Adjusted Sensitivity Analysis (n=314; G=13 Sub-County Clusters)"
putexcel A1:E1, merge txtwrap bold font(Calibri, 11)

putexcel A2 = "Outcome / Specification" B2 = "DiD Estimate (pp)" ///
         C2 = "95% Wild Bootstrap Confidence Set (pp)" D2 = "Bootstrap p-value" E2 = "Bootstrap Weights"
putexcel A2:E2, bold
putexcel A2:E2, border(top, medium)
putexcel A2:E2, border(bottom, thin)

local row = 3

areg enrolled i.post##i.intervention, absorb(study_id) vce(cluster subcounty_id)
lincom 1.post#1.intervention
local est = 100 * r(estimate)
boottest 1.post#1.intervention, cluster(subcounty_id) reps(9999) seed(20261018) nograph
local bp = r(p)
matrix CI = r(CI)
local ci_str = string(100*CI[1,1], "%6.2f") + " to " + string(100*CI[1,2], "%6.2f")
putexcel A`row' = "Primary Model 1: SHA Enrollment (Participant FE)" ///
         B`row' = `=round(`est', 0.01)' C`row' = "`ci_str'" D`row' = `=round(`bp', 0.0001)' E`row' = "Rademacher (default)"
local ++row

areg regpaid i.post##i.intervention, absorb(study_id) vce(cluster subcounty_id)
lincom 1.post#1.intervention
local est = 100 * r(estimate)
boottest 1.post#1.intervention, cluster(subcounty_id) reps(9999) weight(webb) seed(20261018) nograph
local bp = r(p)
matrix CI = r(CI)
local ci_str = string(100*CI[1,1], "%6.2f") + " to " + string(100*CI[1,2], "%6.2f")
putexcel A`row' = "Primary Model 2: Combined Registration & Payment (Participant FE)" ///
         B`row' = `=round(`est', 0.01)' C`row' = "`ci_str'" D`row' = `=round(`bp', 0.0001)' E`row' = "Webb (6-point)"
local ++row

areg enrolled i.post##i.intervention ///
     i.post##c.age i.post##i.marital_status_n i.post##i.occupation_n i.post##i.residence_type_n, ///
     absorb(study_id) vce(cluster subcounty_id)
lincom 1.post#1.intervention
local est = 100 * r(estimate)
boottest 1.post#1.intervention, cluster(subcounty_id) reps(9999) weight(webb) seed(20261018) nograph
local bp = r(p)
matrix CI = r(CI)
local ci_str = string(100*CI[1,1], "%6.2f") + " to " + string(100*CI[1,2], "%6.2f")
putexcel A`row' = "Sensitivity Model 1: SHA Enrollment (Covariate-Adjusted DiD)" ///
         B`row' = `=round(`est', 0.01)' C`row' = "`ci_str'" D`row' = `=round(`bp', 0.0001)' E`row' = "Webb (6-point)"
local ++row

areg regpaid i.post##i.intervention ///
     i.post##c.age i.post##i.marital_status_n i.post##i.occupation_n i.post##i.residence_type_n, ///
     absorb(study_id) vce(cluster subcounty_id)
lincom 1.post#1.intervention
local est = 100 * r(estimate)
boottest 1.post#1.intervention, cluster(subcounty_id) reps(9999) weight(webb) seed(20261018) nograph
local bp = r(p)
matrix CI = r(CI)
local ci_str = string(100*CI[1,1], "%6.2f") + " to " + string(100*CI[1,2], "%6.2f")
putexcel A`row' = "Sensitivity Model 2: Combined Registration & Payment (Covariate-Adjusted DiD)" ///
         B`row' = `=round(`est', 0.01)' C`row' = "`ci_str'" D`row' = `=round(`bp', 0.0001)' E`row' = "Webb (6-point)"
putexcel A`row':E`row', border(bottom, medium)


*===============================================================================
* SECTION 6: TABLE 4.5 — DETERMINANTS OF ENDLINE ENROLLMENT & DIAGNOSTICS
*===============================================================================
display as result _n "=== SECTION 6: TABLE 4.5 — ENDLINE MODIFIED POISSON & DIAGNOSTICS ==="
use "SILC_Master_Analysis.dta", clear

quietly count if missing(enrolled_e)
display "Participants excluded from endline model due to missing outcome: " r(N)
keep if !missing(enrolled_e)
assert _N == 314

tab education4 enrolled_e, row

ranksum age, by(enrolled_e)
ranksum household_adults, by(enrolled_e)
foreach v in sex_n education4 marital_status_n occupation_n monthly_income_n residence_type_n study_arm_n {
    tab `v' enrolled_e, row chi2
}

glm enrolled_e ///
    c.age ib(1).sex_n ib(0).education4 ib(2).marital_status_n ///
    ib(2).occupation_n ib(3).monthly_income_n ib(1).residence_type_n ///
    c.household_adults ib(1).study_arm_n, ///
    family(poisson) link(log) vce(cluster subcounty_id) eform

matrix M = r(table)
matrix B = e(b)
matrix V = e(V)
display "Model converged (1=Yes): " e(converged)
display "Observations analyzed: " e(N) " | Sub-county clusters: " e(N_clust)

* Exact 10-year age interval PR = exp(10 * b_age)
local b_age   = B[1, colnumb(B, "age")]
local se_age  = sqrt(V[colnumb(V, "age"), colnumb(V, "age")])
local z_age   = (10 * `b_age') / (10 * `se_age')
local p_age10 = 2 * normal(-abs(`z_age'))
local pr_age10 = string(exp(10 * `b_age'), "%5.3f")
local ci_age10 = string(exp(10 * (`b_age' - invnormal(0.975)*`se_age')), "%5.3f") + "–" + ///
                 string(exp(10 * (`b_age' + invnormal(0.975)*`se_age')), "%5.3f")
local pv_age10 = cond(`p_age10'<0.001, "<0.001", string(`p_age10', "%5.3f"))

* Pairwise education contrasts: Tertiary (3.education4) vs Primary & Secondary
local b_e1 = B[1, colnumb(B, "1.education4")]
local b_e2 = B[1, colnumb(B, "2.education4")]
local b_e3 = B[1, colnumb(B, "3.education4")]
local i1 = colnumb(V, "1.education4")
local i2 = colnumb(V, "2.education4")
local i3 = colnumb(V, "3.education4")

local diff_tp = `b_e3' - `b_e1'
local se_tp   = sqrt(V[`i3',`i3'] + V[`i1',`i1'] - 2*V[`i3',`i1'])
local p_tp    = 2 * normal(-abs(`diff_tp'/`se_tp'))
local pr_tp   = string(exp(`diff_tp'), "%5.3f")
local ci_tp   = string(exp(`diff_tp' - invnormal(0.975)*`se_tp'), "%5.3f") + "–" + ///
                string(exp(`diff_tp' + invnormal(0.975)*`se_tp'), "%5.3f")
local pv_tp   = cond(`p_tp'<0.001, "<0.001", string(`p_tp', "%5.3f"))

local diff_ts = `b_e3' - `b_e2'
local se_ts   = sqrt(V[`i3',`i3'] + V[`i2',`i2'] - 2*V[`i3',`i2'])
local p_ts    = 2 * normal(-abs(`diff_ts'/`se_ts'))
local pr_ts   = string(exp(`diff_ts'), "%5.3f")
local ci_ts   = string(exp(`diff_ts' - invnormal(0.975)*`se_ts'), "%5.3f") + "–" + ///
                string(exp(`diff_ts' + invnormal(0.975)*`se_ts'), "%5.3f")
local pv_ts   = cond(`p_ts'<0.001, "<0.001", string(`p_ts', "%5.3f"))

quietly regress enrolled_e ///
    c.age ib(1).sex_n ib(0).education4 ib(2).marital_status_n ///
    ib(2).occupation_n ib(3).monthly_income_n ib(1).residence_type_n ///
    c.household_adults ib(1).study_arm_n
estat vif

putexcel set "$outxls", sheet("Table_4_5_Determinants", replace) modify
putexcel A1 = "Table 4.5: Adjusted Modified Poisson Regression of Endline SHA Enrollment (n=314; G=13 Sub-County Clusters)"
putexcel A1:D1, merge txtwrap bold font(Calibri, 11)

putexcel A2 = "Predictor / Contrast" B2 = "Adjusted PR" C2 = "95% CI" D2 = "p-value"
putexcel A2:D2, bold
putexcel A2:D2, border(top, medium)
putexcel A2:D2, border(bottom, thin)

local coln : colnames M
local ncols = colsof(M)
local row = 3
forvalues j = 1/`ncols' {
    local cname : word `j' of `coln'
    if "`cname'" == "_cons" continue
    if M[1,`j'] == 1 & missing(M[4,`j']) {
        putexcel A`row' = "`cname' (Reference)" B`row' = "1.00 (ref.)" C`row' = "—" D`row' = "—"
    }
    else {
        local pr_s = string(M[1,`j'], "%5.3f")
        local ci_s = string(M[5,`j'], "%5.3f") + "–" + string(M[6,`j'], "%5.3f")
        local pv_s = cond(M[4,`j']<0.001, "<0.001", string(M[4,`j'], "%5.3f"))
        putexcel A`row' = "`cname'" B`row' = "`pr_s'" C`row' = "`ci_s'" D`row' = "`pv_s'"
    }
    local ++row
}

putexcel A`row' = "Post-estimation Contrasts"
putexcel A`row':D`row', merge bold
local ++row
putexcel A`row' = "Age: Per 10-year increase" ///
         B`row' = "`pr_age10'" C`row' = "`ci_age10'" D`row' = "`pv_age10'"
local ++row
putexcel A`row' = "Education: Tertiary (n=21) vs. Primary" ///
         B`row' = "`pr_tp'" C`row' = "`ci_tp'" D`row' = "`pv_tp'"
local ++row
putexcel A`row' = "Education: Tertiary (n=21) vs. Secondary" ///
         B`row' = "`pr_ts'" C`row' = "`ci_ts'" D`row' = "`pv_ts'"
putexcel A`row':D`row', border(bottom, medium)


*===============================================================================
* SECTION 7: TABLES 4.6 & 4.7 — BASELINE SHA KNOWLEDGE & RELIABILITY (KR-20)
*===============================================================================
display as result _n "=== SECTION 7: TABLES 4.6 & 4.7 — KNOWLEDGE & KR-20 RELIABILITY ==="
use "SILC_Master_Analysis.dta", clear

alpha know_eligibility know_reg_req know_reg_chan know_late_contrib ///
      know_rationale know_dependants know_financing, item
local kr20 = string(r(alpha), "%5.3f")

putexcel set "$outxls", sheet("Table_4_6_Knowledge_Arm", replace) modify
putexcel A1 = "Table 4.6: Baseline SHA Knowledge by Study Arm (N=315; Pre-Existing Baseline Imbalance)"
putexcel A1:E1, merge txtwrap bold font(Calibri, 11)

putexcel A2 = "Knowledge Item / Composite Measure" B2 = "Control (n=161)" ///
         C2 = "Intervention (n=154)" D2 = "Overall (N=315)" E2 = "p-value"
putexcel A2:E2, bold
putexcel A2:E2, border(top, medium)
putexcel A2:E2, border(bottom, thin)

local row = 3
local kvars "know_eligibility know_reg_req know_reg_chan know_late_contrib know_rationale know_dependants know_financing"
foreach v of local kvars {
    quietly count if `v' == 1 & intervention == 0
    local cs = string(r(N)) + " (" + string(100*r(N)/161, "%4.1f") + "%)"
    quietly count if `v' == 1 & intervention == 1
    local is = string(r(N)) + " (" + string(100*r(N)/154, "%4.1f") + "%)"
    quietly count if `v' == 1
    local os = string(r(N)) + " (" + string(100*r(N)/315, "%4.1f") + "%)"
    quietly tab `v' intervention, chi2
    local ps = cond(r(p)<0.001, "<0.001", string(r(p), "%5.3f"))
    putexcel A`row' = "`v' (Correct)" B`row' = "`cs'" C`row' = "`is'" D`row' = "`os'" E`row' = "`ps'"
    local ++row
}

quietly summarize sha_knowledge_score if intervention == 0, detail
local cm  = string(r(mean), "%4.2f") + " (" + string(r(sd), "%4.2f") + ")"
local cmd = string(r(p50), "%3.0f") + " (" + string(r(p25), "%3.0f") + "–" + string(r(p75), "%3.0f") + ")"
quietly summarize sha_knowledge_score if intervention == 1, detail
local im  = string(r(mean), "%4.2f") + " (" + string(r(sd), "%4.2f") + ")"
local imd = string(r(p50), "%3.0f") + " (" + string(r(p25), "%3.0f") + "–" + string(r(p75), "%3.0f") + ")"
quietly summarize sha_knowledge_score, detail
local om  = string(r(mean), "%4.2f") + " (" + string(r(sd), "%4.2f") + ")"
local omd = string(r(p50), "%3.0f") + " (" + string(r(p25), "%3.0f") + "–" + string(r(p75), "%3.0f") + ")"
quietly ranksum sha_knowledge_score, by(intervention)
local p_karm = cond(2*normal(-abs(r(z)))<0.001, "<0.001", string(2*normal(-abs(r(z))), "%5.3f"))

putexcel A`row' = "Composite Knowledge Score (0–7), mean (SD)" B`row' = "`cm'" C`row' = "`im'" D`row' = "`om'" E`row' = "`p_karm'"
putexcel A`row':E`row', bold
local ++row
putexcel A`row' = "Composite Knowledge Score (0–7), median (IQR)" B`row' = "`cmd'" C`row' = "`imd'" D`row' = "`omd'" E`row' = "—"
local ++row
putexcel A`row' = "Scale internal consistency (7-item KR-20 / Cronbach's alpha)" B`row' = "—" C`row' = "—" D`row' = "`kr20'" E`row' = "—"
putexcel A`row':E`row', border(bottom, medium)

putexcel set "$outxls", sheet("Table_4_7_Knowledge_Enroll", replace) modify
putexcel A1 = "Table 4.7: Association Between Baseline SHA Knowledge Score and Baseline Enrollment (N=315)"
putexcel A1:E1, merge txtwrap bold font(Calibri, 11)

putexcel A2 = "Baseline Enrollment Status" B2 = "n" C2 = "Mean (SD)" D2 = "Median (IQR)" E2 = "Wilcoxon Rank-Sum Test"
putexcel A2:E2, bold
putexcel A2:E2, border(top, medium)
putexcel A2:E2, border(bottom, thin)

quietly ranksum sha_knowledge_score, by(enrolled_b)
local zval = string(r(z), "%6.3f")
local pval = string(2*normal(-abs(r(z))), "%6.4f")

local row = 3
foreach st in 0 1 {
    local slbl = cond(`st'==0, "Not enrolled", "Enrolled")
    quietly summarize sha_knowledge_score if enrolled_b == `st', detail
    local sn  = r(N)
    local sm  = string(r(mean), "%4.2f") + " (" + string(r(sd), "%4.2f") + ")"
    local smd = string(r(p50), "%3.0f") + " (" + string(r(p25), "%3.0f") + "–" + string(r(p75), "%3.0f") + ")"
    local tstr = cond(`st'==0, "z = `zval'; p = `pval'", "")
    putexcel A`row' = "`slbl'" B`row' = `sn' C`row' = "`sm'" D`row' = "`smd'" E`row' = "`tstr'"
    local ++row
}
putexcel A`row' = "Overall" B`row' = 315 C`row' = "`om'" D`row' = "`omd'" E`row' = "—"
putexcel A`row':E`row', bold
putexcel A`row':E`row', border(bottom, medium)


*===============================================================================
* SECTION 8: TABLES 4.8 & 4.9 — EXPLORATORY INTERVENTION EXPERIENCE ANALYSIS
*===============================================================================
display as result _n "=== SECTION 8: TABLES 4.8 & 4.9 — EXPLORATORY EXPERIENCE ANALYSIS ==="
use "SILC_Master_Analysis.dta", clear
keep if intervention == 1 & _merge_exp == 3
assert _N == 154

putexcel set "$outxls", sheet("Table_4_8_Experience", replace) modify
putexcel A1 = "Table 4.8: Participants' Experiences and Satisfaction With the SHA Advocacy Intervention (N=154)"
putexcel A1:D1, merge txtwrap bold font(Calibri, 11)

putexcel A2 = "Experience Indicator" B2 = "Response Category" C2 = "n" D2 = "%"
putexcel A2:D2, bold
putexcel A2:D2, border(top, medium)
putexcel A2:D2, border(bottom, thin)

local row = 3
foreach v in receivedSMS informedSHAThroughGroup CommunityLedMeasures effectiveMeasures ///
             groupSHASatisfaction satisfiedInformationSHA {
    tab `v', missing
    levelsof `v', local(lvls) missing
    foreach l of local lvls {
        quietly count if `v' == "`l'"
        local clbl = cond("`l'"=="", "Unrecorded", "`l'")
        putexcel A`row' = "`v'" B`row' = "`clbl'" C`row' = `r(N)' D`row' = `=round(100*r(N)/154, 0.1)'
        local ++row
    }
}

quietly count if receivedSMS == "yes"
local nsms = r(N)
foreach v in satisfiedWithFriendlinessOfSMS satisfiedHelpfulnessOfSMS howFrequentMessages {
    tab `v' if receivedSMS == "yes", missing
    levelsof `v' if receivedSMS == "yes", local(lvls)
    foreach l of local lvls {
        quietly count if receivedSMS == "yes" & `v' == "`l'"
        putexcel A`row' = "`v' (SMS recipients, n=`nsms')" B`row' = "`l'" ///
                 C`row' = `r(N)' D`row' = `=round(100*r(N)/`nsms', 0.1)'
        local ++row
    }
}
local lastrow = `row' - 1
putexcel A`lastrow':D`lastrow', border(bottom, medium)

putexcel set "$outxls", sheet("Table_4_9_Exploratory", replace) modify
putexcel A1 = "Table 4.9: Exploratory Unadjusted Associations Between Intervention Experiences and Endline Outcomes (N=154)"
putexcel A1:D1, merge txtwrap bold font(Calibri, 11)

putexcel A2 = "Experience Indicator" B2 = "Outcome" C2 = "Pearson chi2 p-value" D2 = "Fisher's Exact p-value"
putexcel A2:D2, bold
putexcel A2:D2, border(top, medium)
putexcel A2:D2, border(bottom, thin)

local row = 3
foreach v in receivedSMS informedSHAThroughGroup CommunityLedMeasures effectiveMeasures ///
             groupSHASatisfaction satisfiedInformationSHA {
    foreach out in enrolled_e regpaid_e {
        local olbl = cond("`out'"=="enrolled_e", "SHA Enrollment (Endline)", "Registered & Paid (Endline)")
        quietly tab `v' `out', row chi2
        local pchi = string(r(p), "%5.3f")
        capture quietly tab `v' `out', exact
        local pfish = cond(!_rc, string(r(p_exact), "%5.3f"), "N/A")
        putexcel A`row' = "`v'" B`row' = "`olbl'" C`row' = "`pchi'" D`row' = "`pfish'"
        local ++row
    }
}

foreach v in satisfiedWithFriendlinessOfSMS satisfiedHelpfulnessOfSMS {
    foreach out in enrolled_e regpaid_e {
        local olbl = cond("`out'"=="enrolled_e", "SHA Enrollment (SMS recipients, n=`nsms')", "Registered & Paid (SMS recipients, n=`nsms')")
        quietly tab `v' `out' if receivedSMS == "yes", row chi2
        local pchi = string(r(p), "%5.3f")
        capture quietly tab `v' `out' if receivedSMS == "yes", exact
        local pfish = cond(!_rc, string(r(p_exact), "%5.3f"), "N/A")
        putexcel A`row' = "`v'" B`row' = "`olbl'" C`row' = "`pchi'" D`row' = "`pfish'"
        local ++row
    }
}
local lastrow = `row' - 1
putexcel A`lastrow':D`lastrow', border(bottom, medium)

*===============================================================================
* CLOSE LOG
*===============================================================================
display as result _n "ALL ANALYSES COMPLETE. Tables saved to: $outxls"
log close
