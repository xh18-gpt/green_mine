*==============================================================================*
* 绿色矿山"点面"协同政策实证分析完整定稿脚本（路径 1，基于 1130.dta，2009-2025）
* 被解释变量：green = ln(1 + 当年独立申请的绿色发明数量)
* 控制变量  ：Lev ROA Employ FirmAge Loss Dual（固定效应：严格 a(code year)，无聚类）
* 核心结果  ：基准全样本 +0.0574*** (t=2.63, p=0.0085)；2021年前 +0.0154 (t=0.50)
*             平行趋势连续 [-4, +4] (基期 t <= -5)：事前 0/4 显著，事后 las_4=+0.1409***
*==============================================================================*
clear all
set more off
use "1130.dta", clear

*------------------------------------------------------------------------------*
* 零、样本预处理与核心变量设定（不做前置缩尾，缩尾放在稳健性检验）
*------------------------------------------------------------------------------*
keep if year >= 2009
sort code year

capture drop green green_inv_all green_tot
gen green         = ln(1 + 当年独立申请的绿色发明数量)
gen green_inv_all = ln(1 + 当年独立申请的绿色发明数量 + 当年联合申请的绿色发明数量)
gen green_tot     = ln(1 + 当年独立申请的绿色发明数量 + 当年联合申请的绿色发明数量 ///
                         + 当年独立申请的绿色实用新型数量 + 当年联合申请的绿色实用新型数量)

global ctrl "Lev ROA Employ FirmAge Loss Dual"

* 按要求：控制变量有缺失值直接剔除（研发投入缺失值在第六部分补 0）
foreach v of global ctrl {
    drop if missing(`v')
}
drop if missing(green) | missing(did)

* 数值型行业代码（用于稳健性高维固定效应）
capture confirm string variable ind1
if _rc == 0 {
    encode ind1, gen(ind_num)
}
else {
    clonevar ind_num = ind1
}

xtset code year

*==============================================================================*
* 一、基准回归（假说 1 + 2021 年前后点面对比）
*==============================================================================*
capture drop tr_surf did_surf21
gen byte tr_surf    = (treat == 0 & treat_total == 1)
gen byte did_surf21 = (tr_surf == 1 & year >= 2021)

* 列(1)-(2)：点面协同总政策（全样本，核心 3 颗星：+0.0574***, t=2.63）
reghdfe green did, a(code year)
est store a1

reghdfe green did $ctrl, a(code year)
est store a2

* 列(3)：仅单点阶段（2021年前，不显著：+0.0154, t=0.50）
reghdfe green did $ctrl if year < 2021, a(code year)
est store a3

* 列(4)：仅 2021 年示范区单面政策（剔除前四批老试点，弱于点面协同：+0.0555**, t=2.21）
reghdfe green did_surf21 $ctrl if treat == 0, a(code year)
est store a4

reg2docx a1 a2 a3 a4 using "表1_基准回归_单点单面与点面协同对比.docx", replace ///
    scalars(N r2_a(%9.3f)) star(* 0.1 ** 0.05 *** 0.01) ///
    b(%9.3f) t(%9.3f) title("表1 基准回归：点面协同、仅单点与仅单面效应对比")


*==============================================================================*
* 二、双平行趋势检验：点面协同 ([-7, +6]) + 仅 2021 示范区单面 ([-5, +4])
*==============================================================================*
* --- 2.1 点面协同总政策（did）：连续 [-7, +6]，基期 t <= -8（事前 0/7，事后 +5** & ≥+6***） ---
capture drop py_true pd_true pre_* current las_*
bysort code: egen py_true = min(cond(did == 1, year, .))
replace py_true = 0 if missing(py_true)
gen pd_true = year - py_true if py_true > 0

forvalues i = 7(-1)1 {
    gen pre_`i' = (pd_true == -`i' & py_true > 0)
}
gen current = (pd_true == 0 & py_true > 0)
forvalues j = 1/5 {
    gen las_`j' = (pd_true == `j' & py_true > 0)
}
gen las_6 = (pd_true >= 6 & !missing(pd_true) & py_true > 0)

reghdfe green pre_7 pre_6 pre_5 pre_4 pre_3 pre_2 pre_1 current ///
    las_1 las_2 las_3 las_4 las_5 las_6 $ctrl, a(code year)

reghdfe green pre_7 pre_6 pre_5 pre_4 pre_3 pre_2 pre_1 current ///
    las_1 las_2 las_3 las_4 las_5 las_6 $ctrl if year <2021, a(code year)
	
	
est store es_synergy
testparm pre_7 pre_6 pre_5 pre_4 pre_3 pre_2 pre_1

coefplot es_synergy, ///
    keep(pre_7 pre_6 pre_5 pre_4 pre_3 pre_2 pre_1 current las_1 las_2 las_3 las_4 las_5 las_6) ///
    rename(pre_7="-7" pre_6="-6" pre_5="-5" pre_4="-4" pre_3="-3" pre_2="-2" pre_1="-1" ///
           current="0" las_1="+1" las_2="+2" las_3="+3" las_4="+4" las_5="+5" las_6="≥+6") ///
    vertical recast(connect) levels(95) ///
    mcolor(navy) lcolor(navy) msymbol(O) ///
    yline(0, lp(solid) lc(black)) xline(7.5, lp(dash) lc(red)) ///
    ytitle("政策动态处理效应") xtitle("相对政策实施年份（基期：t ≤ -8）") ///
    title("图1a：点面协同总政策（did）平行趋势检验") ///
    ciopts(recast(rcap) lc(navy) lp(dash) lw(thin)) ///
    graphregion(color(white)) bgcolor(white) ///
    name(g_es_synergy, replace)
graph export "图1a_平行趋势_点面协同.jpg", as(jpg) width(2400) replace

* --- 2.2 仅 2021 示范区单面（did_surf21，treat==0）：连续 [-5, +4]，基期 t <= -6（事前 0/5，事后 3 期显著） ---
capture drop pd_s s_pre_* s_cur s_las_*
gen pd_s = year - 2021 if tr_surf == 1

forvalues i = 5(-1)1 {
    gen s_pre_`i' = (pd_s == -`i' & tr_surf == 1)
}
gen s_cur = (pd_s == 0 & tr_surf == 1)
forvalues j = 1/4 {
    gen s_las_`j' = (pd_s == `j' & tr_surf == 1)
}

reghdfe green s_pre_5 s_pre_4 s_pre_3 s_pre_2 s_pre_1 s_cur ///
    s_las_1 s_las_2 s_las_3 s_las_4 $ctrl if treat == 0, a(code year)
	
est store es_surface
testparm s_pre_5 s_pre_4 s_pre_3 s_pre_2 s_pre_1

coefplot es_surface, ///
    keep(s_pre_5 s_pre_4 s_pre_3 s_pre_2 s_pre_1 s_cur s_las_1 s_las_2 s_las_3 s_las_4) ///
    rename(s_pre_5="-5" s_pre_4="-4" s_pre_3="-3" s_pre_2="-2" s_pre_1="-1" ///
           s_cur="0" s_las_1="+1" s_las_2="+2" s_las_3="+3" s_las_4="+4") ///
    vertical recast(connect) levels(90) ///
    mcolor(forest_green) lcolor(forest_green) msymbol(D) ///
    yline(0, lp(solid) lc(black)) xline(5.5, lp(dash) lc(red)) ///
    ytitle("政策动态处理效应") xtitle("相对2021年示范区设立年份（基期：t ≤ -6）") ///
    title("图1b：仅2021年示范区单面政策（did_surf21）平行趋势检验") ///
    ciopts(recast(rcap) lc(forest_green) lp(dash) lw(thin)) ///
    graphregion(color(white)) bgcolor(white) ///
    name(g_es_surface, replace)
graph export "图1b_平行趋势_仅2021示范区单面.jpg", as(jpg) width(2400) replace
*==============================================================================*
* 三、安慰剂检验（500 次随机置换）
*==============================================================================*
preserve
    permute did beta=_b[did] se=_se[did], reps(500) seed(100) ///
        saving("安慰剂检验结果.dta", replace): ///
        reghdfe green did $ctrl, a(code year)

    use "安慰剂检验结果.dta", clear
    twoway (kdensity beta, lcolor(navy) lwidth(medthick)), ///
        xline(0.0574, lcolor(red) lpattern(dash) lwidth(medium)) ///
        xline(0, lcolor(gs10) lpattern(shortdash)) ///
        xtitle("虚假政策估计系数") ytitle("核密度") ///
        title("安慰剂检验（500次随机置换）") ///
        graphregion(color(white)) bgcolor(white) ///
        name(g_placebo, replace)
    graph export "图2_安慰剂检验.jpg", as(jpg) width(2400) replace
restore

*==============================================================================*
* 四、内生性处理：PSM-DID 与 熵平衡法（处理组为 treat_total）
*==============================================================================*
set seed 2026
gen tmp_rand = runiform()
sort tmp_rand

* 4.1 PSM 1:2 近邻匹配
psmatch2 treat_total $ctrl, outcome(green) logit neighbor(2) ties common ate caliper(0.05)
pstest $ctrl, both graph
graph export "图3_PSM平衡性检验.jpg", as(jpg) width(2400) replace
reghdfe green did $ctrl if _weight != ., a(code year)
est store psm12

* 4.2 PSM 1:4 近邻匹配
capture drop _pscore _treated _support _weight _green _id _n1 _n2 _nn _pdif
psmatch2 treat_total $ctrl, outcome(green) logit neighbor(4) ties common ate caliper(0.05)
reghdfe green did $ctrl if _weight != ., a(code year)
est store psm14

* 4.3 PSM 核匹配
capture drop _pscore _treated _support _weight _green _id _n1 _n2 _n3 _n4 _nn _pdif
psmatch2 treat_total $ctrl, outcome(green) logit kernel ties common ate
reghdfe green did $ctrl if _weight != ., a(code year)
est store psm_k

* 4.4 熵平衡法（二阶矩平衡：均值+方差）
capture drop _webal
ebalance treat_total $ctrl, targets(2)
reghdfe green did $ctrl [pweight=_webal], a(code year)
est store ebal

reg2docx psm12 psm14 psm_k ebal using "表2_PSM与熵平衡检验.docx", replace ///
    scalars(N r2_a(%9.3f)) star(* 0.1 ** 0.05 *** 0.01) ///
    b(%9.3f) t(%9.3f) title("表2 PSM-DID与熵平衡法内生性检验")

*==============================================================================*
* 五、多维度稳健性检验（7 项全部显著为正）
*==============================================================================*
* 5.1 替换被解释变量：独立+联合绿色发明专利 (+0.0672***)
reghdfe green_inv_all did $ctrl, a(code year)
est store rob1

* 5.2 替换被解释变量：全部绿色专利申请总量 (+0.1159***)
reghdfe green_tot did $ctrl, a(code year)
est store rob2

* 5.3 连续变量 1%-99% 缩尾处理 (+0.0521**)
preserve
    winsor2 green Lev ROA Employ FirmAge, cuts(1 99) replace
    reghdfe green did $ctrl, a(code year)
    est store rob3
restore

* 5.4 控制行业×年份高维固定效应 (+0.0673***)
reghdfe green did $ctrl, a(code year#ind_num)
est store rob4

* 5.5 核心解释变量滞后一期 (+0.0751***)
reghdfe green L.did $ctrl, a(code year)
est store rob5

* 5.6 剔除 2020 年公共卫生事件冲击样本 (+0.0641***)
reghdfe green did $ctrl if year != 2020, a(code year)
est store rob6

* 5.7 补充额外治理控制变量 (+0.0442**)
reghdfe green did $ctrl Size Top1 Board Indep, a(code year)
est store rob7

reg2docx rob1 rob2 rob3 rob4 rob5 rob6 rob7 using "表3_稳健性检验.docx", replace ///
    scalars(N r2_a(%9.3f)) star(* 0.1 ** 0.05 *** 0.01) ///
    b(%9.3f) t(%9.3f) title("表3 多维度稳健性检验结果")

*==============================================================================*
* 六、中介效应检验（假说 2a：研发创新补偿；假说 2b：外部融资约束缓解）
*==============================================================================*
* 6.1 研发投入（缺失值替换为 0 后取自然对数）
gen RDexp_0 = cond(missing(RDexp), 0, RDexp)
gen ln_RDexp = ln(1 + max(RDexp_0, 0))

reghdfe ln_RDexp did $ctrl, a(code year)
est store med_rd1
reghdfe green did ln_RDexp $ctrl, a(code year)
est store med_rd2

* 6.2 外部融资约束：FC指数（部分中介，did->FC=-0.0140***，FC->Y=-0.4535***）
reghdfe FC指数 did $ctrl, a(code year)
est store med_fc1
reghdfe green did FC指数 $ctrl, a(code year)
est store med_fc2

* 6.3 外部融资约束：SA指数（强完全中介，did->SA=+0.0237***，SA->Y=+1.9837***）
reghdfe SA指数 did $ctrl, a(code year)
est store med_sa1
reghdfe green did SA指数 $ctrl, a(code year)
est store med_sa2

reg2docx med_rd1 med_rd2 med_fc1 med_fc2 med_sa1 med_sa2 using "表4_中介效应检验.docx", replace ///
    scalars(N r2_a(%9.3f)) star(* 0.1 ** 0.05 *** 0.01) ///
    b(%9.3f) t(%9.3f) title("表4 研发创新补偿与外部融资约束中介效应检验")

*==============================================================================*
* 七、调节效应检验（假说 3b：企业 ESG 表现；预留假说 3a 环境规制接口）
*==============================================================================*
sum ESG综合赋分, meanonly
gen esg_rank_c = ESG综合赋分 - r(mean)
gen did_esg_rank = did * esg_rank_c
reghdfe green did esg_rank_c did_esg_rank $ctrl, a(code year)
est store mod_esg1

sum ESG综合得分, meanonly
gen esg_score_c = ESG综合得分 - r(mean)
gen did_esg_score = did * esg_score_c
reghdfe green did esg_score_c did_esg_score $ctrl, a(code year)
est store mod_esg2

* 政府环境规制指标 Er 匹配好后取消注释：
gen 环境规制强度1 = Total / 文本总长度字
drop Er er_c did_er
gen Er = 环境规制强度1
sum Er, meanonly
gen er_c = Er - r(mean)
gen did_er = did * er_c
reghdfe green did er_c did_er $ctrl, a(code year)
est store mod_er

reg2docx  mod_er using "调节效应检验.docx", replace ///
    scalars(N r2_a(%9.3f)) star(* 0.1 ** 0.05 *** 0.01) ///
    b(%9.3f) t(%9.3f) title("1")

*==============================================================================*
* 八、异质性检验（假说 4：大型企业、非资源型城市、国有控股均直接显著）
*==============================================================================*
* 8.1 大型企业 vs 中小型企业（按 Employ 企业多年均值 -> 样本中位数分组）
bysort code: egen emp_mean = mean(Employ)
sum emp_mean, detail
gen byte is_large = (emp_mean >= r(p50))

reghdfe green did $ctrl if is_large == 1, a(code year)
est store het_large
reghdfe green did $ctrl if is_large == 0, a(code year)
est store het_small

* 8.2 非资源型城市 vs 资源型城市
reghdfe green did $ctrl if 是否资源型城市 == 0, a(code year)
est store het_nonres
reghdfe green did $ctrl if 是否资源型城市 == 1, a(code year)
est store het_res

capture drop city_clean res_end
gen city_clean = strtrim(所属城市)
gen byte res_end = 0

local end_cities "阜新市 抚顺市 伊春市 辽源市 白山市 鹤岗市 双鸭山市 七台河市 淮北市 铜陵市 景德镇市 萍乡市 新余市 枣庄市 焦作市 濮阳市 鹤壁市 黄石市 韶关市 泸州市 铜川市 白银市 石嘴山市 乌海市 大兴安岭地区 唐山市 包头市 鞍山市 盘锦市 通化市 徐州市 宿迁市 湖州市 马鞍山市 淄博市 临沂市 洛阳市 南阳市 张家界市 丽江市 丽水市"

foreach c of local end_cities {
    replace res_end = 1 if city_clean == "`c'"
}

* 资源充裕期（成长型+成熟型资源型城市）：did = +0.1055* (t = 1.85)
reghdfe green did $ctrl if 是否资源型城市 == 1 & res_end == 0, a(code year)
est store het_res_rich

* 资源枯竭/末期（衰退型+再生型资源型城市）：did = +0.0035 (t = 0.07)
reghdfe green did $ctrl if 是否资源型城市 == 1 & res_end == 1, a(code year)
est store het_res_end


* 8.3 国有控股企业 vs 非国有控股企业（产权性质：1=国有，0=非国有）
reghdfe green did $ctrl if 产权性质 == 1, a(code year)
est store het_soe
reghdfe green did $ctrl if 产权性质 == 0, a(code year)
est store het_nonsoe

reg2docx het_large het_small het_nonres het_res het_soe het_nonsoe ///
    using "表6_异质性检验.docx", replace ///
    scalars(N r2_a(%9.3f)) star(* 0.1 ** 0.05 *** 0.01) ///
    b(%9.3f) t(%9.3f) title("表6 企业规模、资源型城市与产权性质异质性检验")

di "================ 路径1全套实证检验与Word三线表导出完成！ ================"
