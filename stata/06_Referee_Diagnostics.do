/*******************************************************************************
06_Referee_Diagnostics.do
Anchors in the Storm: diagnostics requested by the JDE referees (DEVEC-D-26-00767)
and backup results for the RIB congress deck (Paper/12_Congreso_RIB_ENG.tex).

Author: Luis Castellanos. Drafted with Claude Code on 2026-12-02.
STATUS: written without access to the data, so it has NOT been run yet.
        Every section is wrapped in -capture noisily-: if one section fails, the
        rest still run. Read the log for "ERROR" lines.

WHAT IT DOES (the paper's baseline specification is NOT changed)
  A. Replicates the household-level baseline (Figure 4: 0.160 for sons 18-24) and
     writes the RD design table: bandwidths, effective N by side, support points,
     households exactly at the cutoff, number of clusters, comparison mean.
     The check also computes "mdiff" (mean below minus mean above inside the
     bandwidth): the household-level R plots (R/04_*.R) draw that difference
     with +/-1 SE bars, so the log shows whether Figure 4's 0.160 is an RD
     estimate and whether its bars are 95% intervals.
  A2. Person-level RD (each young person one observation), replicating the
     earlier individual-level results (young men 18-24: 0.272, SE 0.095).
  B. Inference only: same bandwidths, standard errors clustered by 27 states and
     heteroskedasticity-robust (HC1) instead of 5 macro-regions.
  C. Running variable: households at exactly BRL 522.50 coded as eligible (the law
     says "ate meio salario minimo"), donut RD, density test at household level.
  D. Specification at household level: no covariates; separate bandwidths
     (msetwo). Replaces the individual-level method-comparison figure.
  E. Local covariate balance inside the baseline bandwidth (joint test) and
     RD-sample descriptives below/above the cutoff (Referee 1, comment 5).
  F. Pre-program smoothness (Referee 1, comment 8): 2019 attendance at the 2019
     cutoff (BRL 499), and 2019 attendance of the 2020 panel households at the
     2020 cutoff. F3: 2020 attendance against 2019 (pre-AE) income of the same
     households (Referee 2, comment 4: pre-treatment running variable).
  G. Gender (Referee 2, comment 6): pooled local-linear RD with sons/daughters
     interactions, common bandwidth, Wald test. Household-mean and person level.
  H. Transfer cut (Referee 1, comment 3): single mothers received BRL 1,200 a month
     April-August 2020 and BRL 600 September-December. Effects by quarter and a
     test of Q4 (BRL 600) against Q2-Q3.
  I. Legal eligibility: Lei 13.982 art. 2 IV qualifies per-capita income <= 1/2
     minimum wage OR total family income <= 3 minimum wages (BRL 3,135). For
     households with <= 5 members the per-capita cutoff does not change legal
     eligibility. (i) per-capita RD split by household size; (ii) RD at the
     total-income cutoff BRL 3,135 for households with <= 5 members.

OUTPUTS (folder $out_dir)
  06_diag_results.dta / .xlsx  one row per estimate (sheet all_estimates) and
                               RD-sample descriptives (sheets rd_sample_*)
  06_rerun_macros.tex          LaTeX \def macros read by the RIB deck
  Images\06_RD_sons_robustness.png, Images\06_RD_quarter_gender.png
  06_Referee_Diagnostics.log
  -> Upload 06_rerun_macros.tex and the two PNGs to Overleaf, folder Paper/Images/

SIGN CONVENTION
  Every number written by this file is an EFFECT OF ELIGIBILITY (eligible minus
  ineligible). rdrobust reports right-minus-left: with rv = income - cutoff the
  eligible side is on the left, so estimates are multiplied by -1. With
  rve = cutoff - income the eligible side is on the right and no flip is needed;
  rve also puts households exactly at the cutoff on the eligible side.
*******************************************************************************/

version 16.0
clear all
set more off
set varabbrev off
capture log close

/*==============================================================================
0. PATHS AND SETTINGS (edit only this block)
==============================================================================*/
global project_dir "C:\Users\wb593225\OneDrive - WBG\Desktop\Luis - Private\Transfers causal analysis BRA"
global data_file   "$project_dir\Data\03_SEDLAC_panel_2019-2020_with_single_mother.dta"
global out_dir     "$project_dir\Outputs\03_Referee_Diagnostics"
global img_dir     "$out_dir\Images"
capture mkdir "$project_dir\Outputs"
capture mkdir "$out_dir"
capture mkdir "$img_dir"

log using "$out_dir\06_Referee_Diagnostics.log", replace text

* Baseline covariates of the paper (Figure 4 note: household size, urban,
* share of male members, head education). Section A also runs the version
* without head education and prints which one reproduces 0.160.
global covs_base "miembros urbano prop_male nivedu_hh"
global cut2020 = 522.5
global cut2019 = 499
global cut3mw  = 3135

* Packages: rdrobust, rddensity (needs lpdensity)
foreach pkg in rdrobust rddensity lpdensity {
    capture which `pkg'
    if _rc {
        noi di as error "Package `pkg' is missing. Install it with:"
        noi di as error "  net install rdrobust,  from(https://raw.githubusercontent.com/rdpackages/rdrobust/master/stata) replace"
        noi di as error "  net install rddensity, from(https://raw.githubusercontent.com/rdpackages/rddensity/master/stata) replace"
        noi di as error "  net install lpdensity, from(https://raw.githubusercontent.com/nppackages/lpdensity/master/stata) replace"
        exit 199
    }
}
capture restore
noi which rdrobust
noi which rddensity

/*==============================================================================
HELPER PROGRAMS
==============================================================================*/

* --- State identifier (27 UFs) for clustering -------------------------------
capture program drop state_id
program define state_id
    capture drop state_num
    local found 0
    foreach v in uf UF region_est2 {
        capture confirm variable `v'
        if !_rc & `found' == 0 {
            capture confirm string variable `v'
            if !_rc encode `v', gen(state_num)
            else gen state_num = `v'
            local found 1
            noi di as text "State identifier taken from `v'"
        }
    }
    if `found' == 0 {
        noi di as error "No state identifier (uf, UF, region_est2): state-cluster results will be missing"
        gen state_num = .
    }
end

* --- Single-mother household flag for a given year ---------------------------
capture program drop sm_flag
program define sm_flag
    args year
    capture drop sm
    gen byte sm = 0
    local done 0
    capture confirm variable hh_madre_soltera_rob_`year'
    if !_rc {
        replace sm = (hh_madre_soltera_rob_`year' == 1)
        local done 1
        noi di as text "Single-mother flag for `year': hh_madre_soltera_rob_`year'"
    }
    if `done' == 0 {
        capture confirm variable hh_madre_soltera_rob_2020
        if !_rc {
            qui count if hh_madre_soltera_rob_2020 == 1
            if r(N) > 0 {
                replace sm = (hh_madre_soltera_rob_2020 == 1)
                local done 1
                noi di as text "Single-mother flag for `year': hh_madre_soltera_rob_2020 (CHECK: is it the 2020 status carried to `year' rows?)"
                if `year' != 2020 noi tab ano hh_madre_soltera_rob_2020, missing
            }
        }
    }
    qui count if sm == 1
    if r(N) == 0 {
        * Fallback: female head, no spouse in the household, a child of the head under 18
        noi di as text "Single-mother flag not available for `year': built from jefe/hombre/relacion/hijo"
        capture confirm variable relacion
        if _rc {
            noi di as error "Variable relacion missing: cannot build the single-mother flag for `year'"
            exit 111
        }
        tempvar fh sp kd
        bysort idp_h trimestre: egen `fh' = max(jefe == 1 & hombre == 0)
        bysort idp_h trimestre: egen `sp' = max(relacion == 2)
        bysort idp_h trimestre: egen `kd' = max(hijo == 1 & edad < 18)
        replace sm = (`fh' == 1 & `sp' == 0 & `kd' == 1)
    }
end

* --- Household-level data set (same construction as 02_Reestimation_RD_Asiste)
*     build_hh year cutoff [byq]   byq = one row per household-quarter
capture program drop build_hh
program define build_hh
    args year cutoff byq
    use "$data_file", clear
    keep if ano == `year'
    keep if inlist(trimestre, 2, 3, 4)
    keep if cohh == 1
    sm_flag `year'
    keep if sm == 1
    if _N == 0 {
        noi di as error "No single-mother households for `year'"
        exit 2000
    }
    local byv ""
    if "`byq'" == "byq" local byv "trimestre"

    capture drop rv rve tot_inc
    gen double rv  = ipcf - `cutoff'
    gen double rve = `cutoff' - ipcf
    capture confirm variable itf
    if !_rc gen double tot_inc = itf
    else    gen double tot_inc = ipcf * miembros
    capture confirm variable nro_hijos
    if _rc gen nro_hijos = .

    capture drop nivedu_hh head_age prop_male region_num
    bysort idp_h `byv': egen nivedu_hh = max(nivedu * (jefe == 1))
    bysort idp_h `byv': egen head_age  = max(edad * (jefe == 1))
    bysort idp_h `byv': egen prop_male = mean(hombre)
    encode region_est1, gen(region_num)
    state_id

    capture drop young child
    gen byte young = (edad >= 18 & edad < 25)
    gen byte child = (edad < 18)
    gen byte is_sons  = (hijo == 1 & hombre == 1 & young == 1)
    gen byte is_daus  = (hijo == 1 & hombre == 0 & young == 1)
    gen byte is_ych   = (hijo == 1 & young == 1)
    gen byte is_kids  = (hijo == 1 & child == 1)
    gen byte is_boys  = (hijo == 1 & hombre == 1 & child == 1)
    gen byte is_girls = (hijo == 1 & hombre == 0 & child == 1)
    local ylist ""
    foreach g in sons daus ych kids boys girls {
        capture drop a_`g' y_`g' n_`g'
        gen a_`g' = asiste if is_`g' == 1
        bysort idp_h `byv': egen y_`g' = mean(a_`g')
        bysort idp_h `byv': egen n_`g' = total(is_`g')
        local ylist "`ylist' y_`g' n_`g'"
    }
    collapse (first) rv rve ipcf tot_inc miembros urbano prop_male nivedu_hh ///
        head_age nro_hijos region_num state_num `ylist', by(idp_h `byv')
    egen long hhid = group(idp_h)
    * same coding as rdrobust and the paper: exactly BRL 522.50 is ineligible
    gen byte elig = (rv < 0) if !missing(rv)
    qui levelsof region_num, local(lr)
    qui levelsof state_num, local(ls)
    noi di as text "Households: " _N "  | regions: `: word count `lr''  | states: `: word count `ls''"
end

* --- Run rdrobust and post one row of results --------------------------------
*     rdpost section group spec yvar xvar sign      (options in $RDOPTS)
*     sign = -1 when xvar = income - cutoff; +1 when xvar = cutoff - income
capture program drop rdpost
program define rdpost
    args sec grp spc y x sgn
    global RDOK 0
    local opts `"$RDOPTS"'
    capture noisily rdrobust `y' `x', `opts'
    if _rc {
        noi di as error "ERROR in rdrobust: `sec' `grp' `spc'"
        post $PH ("`sec'") ("`grp'") ("`spc'") (.) (.) (.) (.) (.) (.) (.) (.) (.) (.) ///
            (.) (.) (.) (.) (.) (.) (.) (.) (.)
        exit
    }
    local tcl = `sgn' * e(tau_cl)
    local tbc = `sgn' * e(tau_bc)
    local se  = e(se_tau_rb)
    local hl  = e(h_l)
    local hr  = e(h_r)
    local bl  = e(b_l)
    local br  = e(b_r)
    local N   = e(N)
    local Nl  = e(N_h_l)
    local Nr  = e(N_h_r)
    local cil = `tbc' - invnormal(0.975) * `se'
    local ciu = `tbc' + invnormal(0.975) * `se'
    local pv  = 2 * normal(-abs(`tbc' / `se'))
    * eligible side: left when sign = -1, right when sign = +1
    if `sgn' == -1 {
        local Ne = `Nl'
        local Ni = `Nr'
    }
    else {
        local Ne = `Nr'
        local Ni = `Nl'
    }
    * clusters inside the bandwidth
    local ncl = .
    if regexm(`"`opts'"', "cluster +([A-Za-z0-9_]+)") {
        local cv = regexs(1)
        tempvar tg
        qui egen `tg' = tag(`cv') if `x' >= -`hl' & `x' <= `hr' & !missing(`y')
        qui count if `tg' == 1
        local ncl = r(N)
    }
    * distinct support points on each side, households exactly at the cutoff
    tempvar t1 t2
    qui egen `t1' = tag(`x') if `x' < 0 & `x' >= -`hl' & !missing(`y')
    qui count if `t1' == 1
    local sl = r(N)
    qui egen `t2' = tag(`x') if `x' >= 0 & `x' <= `hr' & !missing(`y')
    qui count if `t2' == 1
    local sr = r(N)
    if `sgn' == -1 {
        local se_supp = `sl'
        local si_supp = `sr'
    }
    else {
        local se_supp = `sr'
        local si_supp = `sl'
    }
    qui count if `x' == 0 & !missing(`y')
    local m0 = r(N)
    * comparison mean: ineligible households inside the bandwidth
    if `sgn' == -1 qui sum `y' if `x' >= 0 & `x' <= `hr'
    else           qui sum `y' if `x' < 0 & `x' >= -`hl'
    local cm = r(mean)
    * mean below minus mean above inside the conventional bandwidth, strict
    * inequalities as in 02_Reestimation_RD_Asiste.do (rows "Mean above/below
    * (Conv)"), which is what the household-level R coefficient plots draw
    qui sum `y' if `x' < 0 & `x' > -`hl'
    local mb = r(mean)
    qui sum `y' if `x' > 0 & `x' < `hr'
    local ma = r(mean)
    local md = `sgn' * (`ma' - `mb')
    post $PH ("`sec'") ("`grp'") ("`spc'") (`tcl') (`tbc') (`se') (`cil') (`ciu') (`pv') ///
        (`hl') (`hr') (`bl') (`br') (`N') (`Ne') (`Ni') (`ncl') (`se_supp') (`si_supp') (`m0') (`cm') (`md')
    global RDOK 1
    global RD_h = `hl'
    global RD_b = `bl'
end

* --- Post a linear combination after -lincom- ---------------------------------
*     postlin section group spec bandwidth
capture program drop postlin
program define postlin
    args sec grp spc h
    * conventional local-linear inference (t-based), not bias-corrected
    local est = r(estimate)
    local se  = r(se)
    local cil = r(lb)
    local ciu = r(ub)
    local pv  = r(p)
    local N   = e(N)
    local ncl = e(N_clust)
    post $PH ("`sec'") ("`grp'") ("`spc'") (`est') (`est') (`se') (`cil') (`ciu') (`pv') ///
        (`h') (`h') (.) (.) (`N') (.) (.) (`ncl') (.) (.) (.) (.) (.)
end

/*==============================================================================
RESULTS FILE
==============================================================================*/
tempname PH
global PH `PH'
postfile `PH' str4 section str12 group str24 spec ///
    double(tau tau_bc se_rb ci_l ci_u pval h_l h_r b_l b_r) ///
    double(N Ne Ni nclus supp_e supp_i mass0 cmean mdiff) ///
    using "$out_dir\06_diag_results.dta", replace

local GROUPS "sons daus ych kids boys girls"
local CORE   "sons daus ych kids"

/*==============================================================================
A-E. 2020 CROSS-SECTION, HOUSEHOLD LEVEL
==============================================================================*/
capture noisily {
    build_hh 2020 $cut2020
    save "$out_dir\tmp_hh2020.dta", replace

    * Heaping around the cutoff: most frequent values of per-capita income
    noi di as text _n "=== Most frequent per-capita incomes within BRL 50 of the cutoff ==="
    preserve
    keep if abs(rv) <= 50
    contract ipcf, freq(n_hh)
    gsort -n_hh
    noi list ipcf n_hh in 1/`=min(15, _N)', noobs
    export excel using "$out_dir\06_diag_results.xlsx", sheet("heaping_pm50") sheetreplace firstrow(variables)
    restore
    qui count if rv == 0
    noi di as text "Households with per-capita income exactly BRL 522.50: " r(N)
    post $PH ("C") ("all") ("mass_at_cutoff") (.) (.) (.) (.) (.) (.) (.) (.) (.) (.) ///
        (_N) (.) (.) (.) (.) (.) (r(N)) (.) (.)
}
capture restore

capture noisily {
    use "$out_dir\tmp_hh2020.dta", clear
    foreach g of local GROUPS {
        * A. Baseline (paper) and the version without head education
        global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster region_num) covs($covs_base)"
        rdpost A `g' base y_`g' rv -1
        if $RDOK == 1 {
            local h = $RD_h
            local b = $RD_b
            * B. Inference only: same bandwidths, other variance estimators
            global RDOPTS "c(0) p(1) all masspoints(adjust) h(`h') b(`b') vce(cluster state_num) covs($covs_base)"
            rdpost B `g' state27 y_`g' rv -1
            global RDOPTS "c(0) p(1) all masspoints(adjust) h(`h') b(`b') vce(hc1) covs($covs_base)"
            rdpost B `g' hc1 y_`g' rv -1
        }
        global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster region_num) covs(miembros urbano prop_male)"
        rdpost A `g' base_noedu y_`g' rv -1
        * B. State clusters with the bandwidth re-selected
        global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster state_num) covs($covs_base)"
        rdpost B `g' state27_newh y_`g' rv -1
        * C. Households exactly at BRL 522.50 coded as eligible
        global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster region_num) covs($covs_base)"
        rdpost C `g' mass_elig y_`g' rve 1
        global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster state_num) covs($covs_base)"
        rdpost C `g' mass_elig_state y_`g' rve 1
        * D. Specification variants at household level
        global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster region_num)"
        rdpost D `g' nocovs y_`g' rv -1
        global RDOPTS "c(0) p(1) all masspoints(adjust) bwselect(msetwo) vce(cluster region_num) covs($covs_base)"
        rdpost D `g' msetwo y_`g' rv -1
        global RDOPTS "c(0) p(1) all masspoints(adjust)"
        rdpost D `g' rdplot_spec y_`g' rv -1
        global RDOPTS "c(0) p(2) all masspoints(adjust) vce(cluster region_num) covs($covs_base)"
        rdpost D `g' p2 y_`g' rv -1
    }
}
capture restore

* C. Donut RD (drop households within d reais of the cutoff)
capture noisily {
    foreach d in 1 5 10 20 {
        use "$out_dir\tmp_hh2020.dta", clear
        drop if abs(rv) < `d'
        foreach g of local CORE {
            global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster region_num) covs($covs_base)"
            rdpost C `g' donut`d' y_`g' rv -1
        }
    }
}
capture restore

* C. Density test at household level (one observation per household)
capture noisily {
    use "$out_dir\tmp_hh2020.dta", clear
    foreach xv in rv rve {
        capture noisily rddensity `xv', c(0)
        if !_rc {
            * T_q is right minus left; flip for rv so the sign reads eligible minus ineligible
            local T = cond("`xv'" == "rv", -1, 1) * e(T_q)
            local p = e(pv_q)
            local n = e(N_l) + e(N_r)
            post $PH ("C") ("all") ("density_`xv'") (.) (`T') (.) (.) (.) (`p') ///
                (e(h_l)) (e(h_r)) (.) (.) (`n') (.) (.) (.) (.) (.) (.) (.) (.)
        }
    }
    * same test for households with a son aged 18-24
    keep if n_sons > 0
    capture noisily rddensity rv, c(0)
    if !_rc {
        post $PH ("C") ("sons") ("density_rv") (.) (-e(T_q)) (.) (.) (.) (e(pv_q)) ///
            (e(h_l)) (e(h_r)) (.) (.) (e(N_l) + e(N_r)) (.) (.) (.) (.) (.) (.) (.) (.)
    }
}
capture restore

* E. Local covariate balance and RD-sample descriptives
capture noisily {
    use "$out_dir\tmp_hh2020.dta", clear
    gen byte has_son = (n_sons > 0)
    gen byte has_dau = (n_daus > 0)
    local COVS "miembros urbano prop_male nivedu_hh head_age nro_hijos has_son has_dau"
    * E1. Each covariate, all households, own MSE bandwidth, state clusters
    foreach v of local COVS {
        global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster state_num)"
        rdpost E `v' bal_all `v' rv -1
    }
    * E2. Households with a son 18-24, inside the sons' baseline bandwidth
    global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster region_num) covs($covs_base)"
    rdpost A sons base_again y_sons rv -1
    if $RDOK != 1 error 498
    local hs = $RD_h
    keep if !missing(y_sons) & abs(rv) <= `hs'
    gen double w = 1 - abs(rv) / `hs'
    * RD-sample descriptives (unweighted means inside the bandwidth)
    preserve
    gen one = 1
    collapse (mean) y_sons ipcf `COVS' (sum) households = one, by(elig)
    export excel using "$out_dir\06_diag_results.xlsx", sheet("rd_sample_sons") sheetreplace firstrow(variables)
    restore
    * Joint test: stacked standardized covariates, local linear by side, triangular weights
    local drop has_son
    local JCOVS : list COVS - drop
    local k 0
    foreach v of local JCOVS {
        local ++k
        gen double c`k' = `v'
    }
    keep hhid rv elig w state_num c*
    reshape long c, i(hhid) j(cov)
    drop if missing(c)
    bysort cov: egen double m_ = mean(c)
    bysort cov: egen double s_ = sd(c)
    replace c = (c - m_) / s_ if s_ > 0
    reg c i.cov i.cov#c.rv i.cov#i.elig i.cov#i.elig#c.rv [aw = w], vce(cluster hhid)
    testparm i.cov#i.elig
    local F = r(F)
    local p = r(p)
    post $PH ("E") ("sons") ("joint_balance") (.) (`F') (.) (.) (.) (`p') ///
        (`hs') (`hs') (.) (.) (e(N)) (.) (.) (e(N_clust)) (.) (.) (.) (.) (.)
}
capture restore

* E3. RD-sample descriptives for all households inside the sons' bandwidth
capture noisily {
    use "$out_dir\tmp_hh2020.dta", clear
    global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster region_num) covs($covs_base)"
    quietly rdrobust y_sons rv, $RDOPTS
    local hs = e(h_l)
    keep if abs(rv) <= `hs'
    gen one = 1
    collapse (mean) ipcf miembros urbano prop_male nivedu_hh head_age nro_hijos ///
        y_sons y_daus y_kids (sum) households = one, by(elig)
    export excel using "$out_dir\06_diag_results.xlsx", sheet("rd_sample_allhh") sheetreplace firstrow(variables)
}
capture restore

/*==============================================================================
A2. PERSON-LEVEL RD (each young person is one observation)
    Earlier person-level results (UNAL deck, Nov 2025): young men 18-24 0.272
    (SE 0.095), young women 18-24 -0.022 (0.057), all 18-24 0.189 (0.061),
    children under 18 -0.002 (0.014).
==============================================================================*/
capture noisily {
    use "$data_file", clear
    keep if ano == 2020 & inlist(trimestre, 2, 3, 4) & cohh == 1
    sm_flag 2020
    keep if sm == 1
    gen double rv = ipcf - $cut2020
    bysort idp_h: egen nivedu_hh = max(nivedu * (jefe == 1))
    capture drop region_num
    encode region_est1, gen(region_num)
    state_id
    gen byte jefe_i = (jefe == 1)
    gen byte hijo_i = (hijo == 1)
    foreach g in ym yw y kid {
        * covariates that vary within the group (no constant columns)
        if inlist("`g'", "ym", "yw") local pcovs "hijo_i miembros urbano nivedu_hh"
        if "`g'" == "y"              local pcovs "hombre jefe_i hijo_i miembros urbano nivedu_hh"
        if "`g'" == "kid"            local pcovs "hombre miembros urbano nivedu_hh"
        preserve
        capture noisily {
            if "`g'" == "ym"  keep if hombre == 1 & edad >= 18 & edad < 25
            if "`g'" == "yw"  keep if hombre == 0 & edad >= 18 & edad < 25
            if "`g'" == "y"   keep if edad >= 18 & edad < 25
            if "`g'" == "kid" keep if hijo == 1 & edad < 18
            global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster region_num) covs(`pcovs')"
            rdpost A `g' person asiste rv -1
            if $RDOK == 1 {
                local h = $RD_h
                local b = $RD_b
                global RDOPTS "c(0) p(1) all masspoints(adjust) h(`h') b(`b') vce(cluster state_num) covs(`pcovs')"
                rdpost B `g' person_state27 asiste rv -1
            }
        }
        restore
    }
}
capture restore

/*==============================================================================
F. PRE-PROGRAM SMOOTHNESS
==============================================================================*/
* F1. 2019 cross-section at the 2019 cutoff (half the 2019 minimum wage, BRL 499)
capture noisily {
    build_hh 2019 $cut2019
    foreach g of local CORE {
        global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster region_num) covs($covs_base)"
        rdpost F `g' pre2019_499 y_`g' rv -1
        global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster state_num) covs($covs_base)"
        rdpost F `g' pre2019_499_state y_`g' rv -1
    }
}
capture restore

* F2. 2019 attendance of the 2020 households, at the 2020 cutoff (panel)
capture noisily {
    use "$data_file", clear
    keep if idp_match_individual == 1
    preserve
    keep if ano == 2019
    replace ipcf = . if cohh != 1
    sort idp_i trimestre
    by idp_i: keep if _n == 1
    keep idp_i asiste ipcf
    rename (asiste ipcf) (asiste_2019 ipcf_2019)
    tempfile a19
    save `a19'
    restore
    keep if ano == 2020 & inlist(trimestre, 2, 3, 4) & cohh == 1
    sm_flag 2020
    keep if sm == 1
    merge m:1 idp_i using `a19', keep(match) nogenerate
    gen double rv = ipcf - $cut2020
    bysort idp_h: egen nivedu_hh = max(nivedu * (jefe == 1))
    bysort idp_h: egen prop_male = mean(hombre)
    capture drop region_num
    encode region_est1, gen(region_num)
    state_id
    gen byte young = (edad >= 18 & edad < 25)
    gen byte is_sons = (hijo == 1 & hombre == 1 & young == 1)
    gen byte is_daus = (hijo == 1 & hombre == 0 & young == 1)
    gen byte is_kids = (hijo == 1 & edad < 18)
    foreach g in sons daus kids {
        gen a_`g' = asiste_2019 if is_`g' == 1
        bysort idp_h: egen y_`g' = mean(a_`g')
        gen b_`g' = asiste if is_`g' == 1
        bysort idp_h: egen z_`g' = mean(b_`g')
    }
    * 2019 household per-capita income (pre-AE) of the same households
    bysort idp_h: egen double ipcf19_hh = mean(ipcf_2019)
    * 2019 income against the 2019 half minimum wage (BRL 499), as in F1;
    * a reduced form on a proxy for 2020 eligibility, so it is attenuated
    gen double rv19 = ipcf19_hh - $cut2019
    collapse (first) rv rv19 miembros urbano prop_male nivedu_hh region_num state_num ///
        y_sons y_daus y_kids z_sons z_daus z_kids, by(idp_h)
    foreach g in sons daus kids {
        global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster region_num) covs($covs_base)"
        * F2: outcome measured in 2019, running variable 2020 income
        rdpost F `g' lag2019 y_`g' rv -1
        * F3: outcome measured in 2020, running variable 2019 income (pre-treatment)
        rdpost F `g' inc2019 z_`g' rv19 -1
    }
}
capture restore

/*==============================================================================
G. GENDER: POOLED RD WITH INTERACTIONS AND WALD TEST
==============================================================================*/
* G1. Household-mean estimand (as in the paper)
capture noisily {
    use "$out_dir\tmp_hh2020.dta", clear
    keep hhid rv rve elig y_sons y_daus $covs_base region_num state_num
    rename (y_sons y_daus) (yg1 yg2)
    reshape long yg, i(hhid) j(g)
    drop if missing(yg)
    gen byte fem = (g == 2)
    * common MSE-optimal bandwidth for the pooled outcome
    rdrobust yg rv, c(0) p(1) masspoints(adjust) vce(cluster hhid) covs($covs_base)
    local hc = e(h_l)
    gen double w = 1 - abs(rv) / `hc' if abs(rv) <= `hc'
    foreach cl in hhid state_num {
        reg yg i.fem##i.elig##c.rv $covs_base [aw = w] if abs(rv) <= `hc', vce(cluster `cl')
        lincom 1.elig
        postlin G sons pooled_hh_`cl' `hc'
        lincom 1.elig + 1.fem#1.elig
        postlin G daus pooled_hh_`cl' `hc'
        lincom 1.fem#1.elig
        postlin G diff pooled_hh_`cl' `hc'
    }
}
capture restore

* G2. Person-level estimand (each son/daughter 18-24 is one observation)
capture noisily {
    use "$data_file", clear
    keep if ano == 2020 & inlist(trimestre, 2, 3, 4) & cohh == 1
    sm_flag 2020
    keep if sm == 1
    gen double rv = ipcf - $cut2020
    gen byte elig = (rv < 0) if !missing(rv)
    bysort idp_h: egen nivedu_hh = max(nivedu * (jefe == 1))
    bysort idp_h: egen prop_male = mean(hombre)
    capture drop region_num
    encode region_est1, gen(region_num)
    state_id
    egen long hhid = group(idp_h)
    keep if hijo == 1 & edad >= 18 & edad < 25 & !missing(asiste)
    gen byte fem = (hombre == 0)
    rdrobust asiste rv, c(0) p(1) masspoints(adjust) vce(cluster hhid) covs($covs_base)
    local hc = e(h_l)
    gen double w = 1 - abs(rv) / `hc' if abs(rv) <= `hc'
    foreach cl in hhid state_num {
        reg asiste i.fem##i.elig##c.rv $covs_base [aw = w] if abs(rv) <= `hc', vce(cluster `cl')
        lincom 1.elig
        postlin G sons person_`cl' `hc'
        lincom 1.elig + 1.fem#1.elig
        postlin G daus person_`cl' `hc'
        lincom 1.fem#1.elig
        postlin G diff person_`cl' `hc'
    }
}
capture restore

/*==============================================================================
H. TRANSFER CUT: EFFECTS BY QUARTER
   Q2 (Apr-Jun) and most of Q3 (Jul-Aug): BRL 1,200 a month; Sep-Dec: BRL 600.
==============================================================================*/
capture noisily {
    build_hh 2020 $cut2020 byq
    save "$out_dir\tmp_hhq2020.dta", replace
    foreach q in 2 3 4 {
        use "$out_dir\tmp_hhq2020.dta", clear
        keep if trimestre == `q'
        foreach g of local CORE {
            global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster region_num) covs($covs_base)"
            rdpost H `g' q`q' y_`g' rv -1
        }
    }
}
capture restore
capture noisily {
    use "$out_dir\tmp_hhq2020.dta", clear
    gen byte low = (trimestre == 4)
    foreach g in sons daus kids {
        preserve
        capture noisily {
            keep if !missing(y_`g')
            rdrobust y_`g' rv, c(0) p(1) masspoints(adjust) vce(cluster hhid) covs($covs_base)
            local hc = e(h_l)
            gen double w = 1 - abs(rv) / `hc' if abs(rv) <= `hc'
            reg y_`g' i.low##i.elig##c.rv $covs_base [aw = w] if abs(rv) <= `hc', vce(cluster hhid)
            lincom 1.elig
            postlin H `g' high_q2q3 `hc'
            lincom 1.elig + 1.low#1.elig
            postlin H `g' low_q4 `hc'
            lincom 1.low#1.elig
            postlin H `g' cut_diff `hc'
        }
        restore
    }
}
capture restore

/*==============================================================================
I. LEGAL ELIGIBILITY: PER-CAPITA OR TOTAL-INCOME RULE
==============================================================================*/
* I1. Per-capita RD by household size: <= 5 members (per-capita cutoff does not
*     change legal eligibility) and >= 6 members (it does)
capture noisily {
    foreach s in le5 ge6 {
        use "$out_dir\tmp_hh2020.dta", clear
        if "`s'" == "le5" keep if miembros <= 5
        else              keep if miembros >= 6
        foreach g of local CORE {
            global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster region_num) covs($covs_base)"
            rdpost I `g' size_`s' y_`g' rv -1
        }
    }
}
capture restore
* I2. RD at total family income BRL 3,135 (3 minimum wages), households <= 5 members
capture noisily {
    use "$out_dir\tmp_hh2020.dta", clear
    keep if miembros <= 5
    gen double rvt = $cut3mw - tot_inc
    foreach g of local CORE {
        global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster region_num) covs($covs_base)"
        rdpost I `g' total3mw y_`g' rvt 1
        global RDOPTS "c(0) p(1) all masspoints(adjust) vce(cluster state_num) covs($covs_base)"
        rdpost I `g' total3mw_state y_`g' rvt 1
    }
    capture noisily rddensity rvt, c(0)
    if !_rc {
        post $PH ("I") ("all") ("density_total3mw") (.) (e(T_q)) (.) (.) (.) (e(pv_q)) ///
            (e(h_l)) (e(h_r)) (.) (.) (e(N_l) + e(N_r)) (.) (.) (.) (.) (.) (.) (.) (.)
    }
}
capture restore

postclose $PH
capture restore

/*==============================================================================
EXPORT: EXCEL, REPLICATION CHECK, FIGURES, LATEX MACROS
==============================================================================*/
use "$out_dir\06_diag_results.dta", clear
gen str48 key = section + "_" + group + "_" + spec
order key
save "$out_dir\06_diag_results.dta", replace
export excel using "$out_dir\06_diag_results.xlsx", sheet("all_estimates") sheetreplace firstrow(variables)

noi di as text _n "=== REPLICATION CHECK ==="
noi di as text "Paper Figure 4 shows 0.160 for sons 18-24 with bars from about 0.049 to 0.272."
noi di as text "tau = conventional RD, tau_bc = bias-corrected RD, mdiff = mean below minus mean"
noi di as text "above inside the bandwidth (what the household-level R plots compute)."
noi di as text "If 0.160 equals mdiff, Figure 4 is not an RD estimate; if (0.272-0.049)/2 equals"
noi di as text "the SE, its bars are +/-1 SE rather than 95% intervals."
noi list key tau tau_bc mdiff se_rb ci_l ci_u pval h_l Ne Ni nclus ///
    if inlist(key, "A_sons_base", "A_sons_base_noedu", "A_daus_base", "A_kids_base"), noobs
noi di as text "Person level (earlier results: young men 0.272, SE 0.095):"
noi list key tau tau_bc se_rb ci_l ci_u pval Ne Ni nclus if section == "A" & spec == "person", noobs

* --- Figure 1: robustness of the sons' estimate (pp) --------------------------
capture noisily {
    use "$out_dir\06_diag_results.dta", clear
    gen order = .
    replace order = 1  if key == "A_sons_base"
    replace order = 2  if key == "B_sons_state27"
    replace order = 3  if key == "B_sons_hc1"
    replace order = 4  if key == "C_sons_mass_elig"
    replace order = 5  if key == "C_sons_donut5"
    replace order = 6  if key == "C_sons_donut10"
    replace order = 7  if key == "D_sons_nocovs"
    replace order = 8  if key == "D_sons_msetwo"
    replace order = 9  if key == "F_sons_pre2019_499"
    replace order = 10 if key == "F_sons_lag2019"
    replace order = 11 if key == "F_sons_inc2019"
    replace order = 12 if key == "I_sons_size_le5"
    replace order = 13 if key == "I_sons_total3mw"
    keep if !missing(order) & !missing(tau_bc)
    foreach v in tau_bc ci_l ci_u {
        replace `v' = 100 * `v'
    }
    label define ordl 1 "Main (5 region clusters)" 2 "27 state clusters, same bandwidth" ///
        3 "Robust SE (HC1), same bandwidth" 4 "At BRL 522.50 coded eligible" ///
        5 "Excluding within BRL 5" 6 "Excluding within BRL 10" 7 "No covariates" ///
        8 "Separate bandwidths by side" 9 "2019 outcome, 2019 cutoff BRL 499" ///
        10 "2019 outcome, 2020 cutoff" 11 "2020 outcome, 2019 income" ///
        12 "Households of 5 or fewer" 13 "Total income cutoff BRL 3,135", replace
    label values order ordl
    qui sum tau_bc if key == "A_sons_base"
    local b0 = r(mean)
    twoway (rcap ci_l ci_u order, horizontal lcolor("29 106 150") lwidth(medthick)) ///
           (scatter order tau_bc, mcolor("11 37 69") msymbol(O) msize(medlarge)), ///
        ylabel(1(1)13, valuelabel angle(0) labsize(medsmall) nogrid) yscale(reverse) ///
        xline(0, lcolor(gs8)) xline(`b0', lpattern(dash) lcolor("192 57 43")) ///
        xtitle("Effect on attendance of sons aged 18-24 (percentage points)", size(medsmall)) ///
        ytitle("") legend(off) graphregion(color(white)) plotregion(color(white)) ///
        xsize(10) ysize(6)
    graph export "$img_dir\06_RD_sons_robustness.png", replace width(2400)
}
capture restore

* --- Figure 2: by quarter, sons vs daughters (pp) -----------------------------
capture noisily {
    use "$out_dir\06_diag_results.dta", clear
    keep if section == "H" & inlist(group, "sons", "daus") & inlist(spec, "q2", "q3", "q4")
    foreach v in tau_bc ci_l ci_u {
        replace `v' = 100 * `v'
    }
    gen q = real(substr(spec, 2, 1))
    gen xpos = q - 0.08 if group == "sons"
    replace xpos = q + 0.08 if group == "daus"
    twoway (rcap ci_l ci_u xpos if group == "sons", lcolor("11 37 69")) ///
           (scatter tau_bc xpos if group == "sons", mcolor("11 37 69") msymbol(O)) ///
           (rcap ci_l ci_u xpos if group == "daus", lcolor("230 159 0")) ///
           (scatter tau_bc xpos if group == "daus", mcolor("230 159 0") msymbol(D)), ///
        xlabel(2 "Q2: BRL 1,200" 3 "Q3: BRL 1,200 (Jul-Aug), BRL 600 (Sep)" 4 "Q4: BRL 600", labsize(medsmall)) ///
        yline(0, lcolor(gs8)) ytitle("Effect on attendance (percentage points)") xtitle("") ///
        legend(order(2 "Sons 18-24" 4 "Daughters 18-24") rows(1) position(6)) ///
        graphregion(color(white)) plotregion(color(white)) xsize(10) ysize(6)
    graph export "$img_dir\06_RD_quarter_gender.png", replace width(2400)
}
capture restore

* --- LaTeX macros for the deck ------------------------------------------------
use "$out_dir\06_diag_results.dta", clear

capture program drop wmac
program define wmac
    * wmac macroname key variable format [scale]
    args mname k var fmt scale
    if "`scale'" == "" local scale 1
    qui sum `var' if key == "`k'"
    local v = r(mean)
    if r(N) == 0 | missing(`v') {
        file write mac _char(92) "def" _char(92) "`mname'{n.a.}" _n
        exit
    }
    if "`fmt'" == "p" {
        if `v' < 0.001 file write mac _char(92) "def" _char(92) "`mname'{" _char(92) "textless{}0.001}" _n
        else {
            local s = strtrim(string(`v', "%5.3f"))
            file write mac _char(92) "def" _char(92) "`mname'{`s'}" _n
        }
        exit
    }
    local v = `v' * `scale'
    local s = strtrim(string(abs(`v'), "`fmt'"))
    if `v' < 0 & real("`s'") != 0 file write mac _char(92) "def" _char(92) "`mname'{" _char(92) "textminus{}`s'}" _n
    else file write mac _char(92) "def" _char(92) "`mname'{`s'}" _n
end

* effect (pp, one decimal), 95% CI (pp, no decimals) and p-value
capture program drop wtrip
program define wtrip
    args stem k
    wmac `stem'     `k' tau_bc %5.1f 100
    wmac `stem'Lo   `k' ci_l   %5.0f 100
    wmac `stem'Hi   `k' ci_u   %5.0f 100
    wmac `stem'P    `k' pval   p
end

capture file close mac
file open mac using "$out_dir\06_rerun_macros.tex", write replace
file write mac "% Written by 06_Referee_Diagnostics.do on `c(current_date)' `c(current_time)'" _n
file write mac "% Effects and CIs in percentage points (eligible minus ineligible)." _n
file write mac _char(92) "def" _char(92) "dxRunDate{`c(current_date)'}" _n

* A-I by household group
foreach pair in "Sons sons" "Daus daus" "Ych ych" "Kids kids" {
    local S : word 1 of `pair'
    local g : word 2 of `pair'
    wtrip dx`S'Base   A_`g'_base
    wmac  dx`S'Mdiff  A_`g'_base mdiff   %5.1f 100
    wmac  dx`S'Conv   A_`g'_base tau     %5.1f 100
    wmac  dx`S'H      A_`g'_base h_l     %4.0f
    wmac  dx`S'B      A_`g'_base b_l     %4.0f
    wmac  dx`S'Ne     A_`g'_base Ne      %5.0f
    wmac  dx`S'Ni     A_`g'_base Ni      %5.0f
    wmac  dx`S'N      A_`g'_base N       %5.0f
    wmac  dx`S'SuppE  A_`g'_base supp_e  %5.0f
    wmac  dx`S'SuppI  A_`g'_base supp_i  %5.0f
    wmac  dx`S'Mass   A_`g'_base mass0   %5.0f
    wmac  dx`S'ClReg  A_`g'_base nclus   %3.0f
    wmac  dx`S'Cmean  A_`g'_base cmean   %4.0f 100
    wtrip dx`S'NoEdu  A_`g'_base_noedu
    wtrip dx`S'State  B_`g'_state27
    wmac  dx`S'ClState B_`g'_state27 nclus %3.0f
    wtrip dx`S'Hc     B_`g'_hc1
    wtrip dx`S'StateNewH B_`g'_state27_newh
    wtrip dx`S'MassElig C_`g'_mass_elig
    wtrip dx`S'MassEligState C_`g'_mass_elig_state
    wtrip dx`S'DonutFive C_`g'_donut5
    wtrip dx`S'DonutTen  C_`g'_donut10
    wtrip dx`S'DonutTwenty C_`g'_donut20
    wtrip dx`S'NoCov  D_`g'_nocovs
    wtrip dx`S'Msetwo D_`g'_msetwo
    wtrip dx`S'PlotSpec D_`g'_rdplot_spec
    wtrip dx`S'Ptwo   D_`g'_p2
    wtrip dx`S'Pre    F_`g'_pre2019_499
    wtrip dx`S'Lag    F_`g'_lag2019
    wtrip dx`S'IncPre F_`g'_inc2019
    wtrip dx`S'Qtwo   H_`g'_q2
    wtrip dx`S'Qthree H_`g'_q3
    wtrip dx`S'Qfour  H_`g'_q4
    wtrip dx`S'High   H_`g'_high_q2q3
    wtrip dx`S'Low    H_`g'_low_q4
    wtrip dx`S'Cut    H_`g'_cut_diff
    wtrip dx`S'Small  I_`g'_size_le5
    wtrip dx`S'Large  I_`g'_size_ge6
    wtrip dx`S'Total  I_`g'_total3mw
    wmac  dx`S'TotalNe I_`g'_total3mw Ne %5.0f
    wmac  dx`S'TotalNi I_`g'_total3mw Ni %5.0f
    wtrip dx`S'TotalState I_`g'_total3mw_state
}
capture restore
* A2. person level
foreach pair in "Ym ym" "Yw yw" "Y y" "Kid kid" {
    local S : word 1 of `pair'
    local g : word 2 of `pair'
    wtrip dx`S'Pers      A_`g'_person
    wtrip dx`S'PersState B_`g'_person_state27
    wmac  dx`S'PersNe    A_`g'_person Ne %5.0f
    wmac  dx`S'PersNi    A_`g'_person Ni %5.0f
}
capture restore
* C. density and mass point
wmac dxDensP       C_all_density_rv       pval p
wmac dxDensEligP   C_all_density_rve      pval p
wmac dxDensSonsP   C_sons_density_rv      pval p
wmac dxDensTotalP  I_all_density_total3mw pval p
wmac dxMassCount   C_all_mass_at_cutoff   mass0 %5.0f
wmac dxHHCount     C_all_mass_at_cutoff   N     %6.0f
* E. balance (urban and has-son in pp; household size in members)
wmac  dxBalJointP  E_sons_joint_balance  pval p
wtrip dxBalUrban   E_urbano_bal_all
wtrip dxBalHasSon  E_has_son_bal_all
wtrip dxBalHasDau  E_has_dau_bal_all
wmac  dxBalSize    E_miembros_bal_all tau_bc %5.2f
wmac  dxBalSizeP   E_miembros_bal_all pval   p
* G. gender
wtrip dxGenSons    G_sons_pooled_hh_hhid
wtrip dxGenDaus    G_daus_pooled_hh_hhid
wtrip dxGenDiff    G_diff_pooled_hh_hhid
wmac  dxGenDiffPState G_diff_pooled_hh_state_num pval p
wmac  dxGenH       G_diff_pooled_hh_hhid h_l %4.0f
wtrip dxGenPersDiff G_diff_person_hhid
wmac  dxGenPersDiffPState G_diff_person_state_num pval p
file close mac

noi di as text _n "=== DONE ==="
noi di as text "Upload to Overleaf (folder Paper/Images/):"
noi di as text "  $out_dir\06_rerun_macros.tex"
noi di as text "  $img_dir\06_RD_sons_robustness.png"
noi di as text "  $img_dir\06_RD_quarter_gender.png"
noi di as text "Send back: $out_dir\06_diag_results.xlsx and the log."

capture erase "$out_dir\tmp_hh2020.dta"
capture erase "$out_dir\tmp_hhq2020.dta"
log close
