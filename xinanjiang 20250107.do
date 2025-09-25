cd C:\中央财经大学（2022-2027）\科研\新安江流域\数据
use xinanjiang.dta, clear
egen region=group(city)
xtset year region
sum
gen lnpollution=ln(pollution)
gen lnopen=ln(open)
gen lntech=ln(technology)
gen lnpopulation=ln(population)
gen lnhumancapital=ln(humancapital)
gen time2009 = 1 if year >= 2009
replace time2009 =0 if year <2009
gen time2010 = 1 if year >= 2010
replace time2010 =0 if year <2010
gen time2012 = 1 if year >= 2012
replace time2012 =0 if year <2012
gen didtime2012=did*time2012
gen time2013 = 1 if year >= 2013
replace time2013 =0 if year <2013
gen didtime2013=did*time2013
gen time2014 = 1 if year >= 2014
replace time2014 =0 if year <2014
gen didtime2014=did*time2014
gen time2015 = 1 if year >= 2015
replace time2015 =0 if year <2015
gen didtime2015=did*time2015
gen time2016 = 1 if year >= 2016
replace time2016 =0 if year <2016
gen didtime2016=did*time2016
gen time2017 = 1 if year >= 2017
replace time2017 =0 if year <2017
gen didtime2017=did*time2017
gen time2018 = 1 if year >= 2018
replace time2018 =0 if year <2018
gen didtime2018=did*time2018
gen did2011 = treated * time2011
gen did2018 = treated * time2018
gen lnpollution10=lnpollution/10
*基准回归*
reghdfe lnpollution10 did2011 lnopen lntech lnpopulation urban structure,cluster(region)
est store base1
reghdfe lnpollution10 did2018 lnopen lntech lnpopulation urban structure,cluster(region)
est store base2
reghdfe lnpollution10 did2011 lnopen lntech lnpopulation urban structure,absorb(region year) cluster(region)
est store base3
reghdfe lnpollution10 did2018 lnopen lntech lnpopulation urban structure,absorb(year) cluster(region)
est store base4
esttab base1 base2 base3 base4 using C:\中央财经大学（2022-2027）\科研\新安江流域\数据\base20250107.rtf,replace b(%12.3f) se(%12.3f) nogap compress ///
s(N r2 ar2) star(* 0.1 ** 0.05 *** 0.01)


xtreg lnpollution treated##time2018 lnopen lntech lnpopulation urban structure,r
xtreg lnpollution treated time2018 did2018 lnopen lntech lnpopulation urban structure,r
xtreg lnpollution treated#time2011 lnopen lntech lnpopulation urban structure,r
xtreg lnpollution did time2011 didtime2018 treated lnopen lntech lnpopulation urban structure
synth lnpollution treated##time2011 lnopen lntech lnpopulation urban structure lnincome, trunit(杭州 黄山) trperiod(1989) xperiod(2000(1)2011) figure nested keep(smoking_synth)
didtime2016 didtime2017 didtime2018
*平行趋势检验*
*法1：绘制处理组和控制组的时间趋势图*
egen mean_lnpollution=mean(lnpollution), by(year treated)

graph twoway (connect mean_lnpollution year if treat==1,sort) (connect mean_lnpollution year if treat==0,sort lpattern(dash)), ///
xline(2012,lpattern(dash) lcolor(gray)) ///
xline(2018,lpattern(dash) lcolor(red)) ///
ytitle("污染排放强度") xtitle("年份") ///
ylabel(,labsize(*0.75)) xlabel(,labsize(*0.75)) ///
legend(label(1 "实验组") label( 2 "对照组")) ///图例
xlabel(2000 (2) 2022)  graphregion(color(white)) //白底


egen mean_gtfp=mean(gtfp), by(year treated)

graph twoway (connect mean_gtfp year if treat==1,sort) (connect mean_gtfp year if treat==0,sort lpattern(dash)), ///
xline(2011,lpattern(dash) lcolor(gray)) ///
xline(2018,lpattern(dash) lcolor(red)) ///
ytitle("y") xtitle("年度") ///
ylabel(,labsize(*0.75)) xlabel(,labsize(*0.75)) ///
legend(label(1 "处理组") label( 2 "控制组")) ///图例
xlabel(2000 (2) 2021)  graphregion(color(white)) //白底

*法2：事件研究法*
gen policy = year - 2018
tab policy
replace policy = -10 if policy < -10
replace policy = 10 if policy > 10
//首先生成年份虚拟变量与实验组虚拟变量的交互项
forvalues i = 10(-1)1{
  gen pre_`i' = (policy == -`i' & treat == 1) 
}

gen current = (policy == 0 & treat == 1)

forvalues j = 1(1)10{
  gen  post_`j' = (policy == `j' & treat == 1)
}

drop pre_1 //将政策前第一期作为基准组，很重要！！！

xtreg lnpollution pre_* current  post_* i.year,fe r //将这些交互项作为解释变量进行回归

coefplot, baselevels ///
keep(pre_* current post_*) ///
vertical ///转置图形
yline(0,lcolor(edkblue*0.8)) ///加入y=0这条虚线 
xline(4, lwidth(vthin) lpattern(dash) lcolor(teal)) ///
xline(10, lwidth(vthin) lpattern(dash) lcolor(red)) ///
ylabel(,labsize(*0.75)) xlabel(,labsize(*0.75)) ///
ytitle("政策动态效应", size(small)) ///加入Y轴标题,大小small
xtitle("政策时点", size(small)) ///加入X轴标题，大小small 
addplot(line @b @at) ///增加点之间的连线
ciopts(lpattern(dash) recast(rcap) msize(medium)) ///CI为虚线上下封口
msymbol(circle_hollow) ///plot空心格式
scheme(s1mono)

drop policy
drop current
forvalues i = 10(-1)1{
  drop pre_`i'
}
forvalues j = 1(1)10{
  drop post_`j'
}
*安慰剂检验*

permute did2018 beta = _b[did2018] se = _se[did2018] df = e(df_r), ///
 reps(500) seed(123) saving("simulations2018.dta"): ///
 reghdfe lnpollution did2018 lnopen lntech lnpopulation urban structure,absorb(region year) cluster(region)

use "simulations2018.dta", clear
gen t_value = beta / se
gen p_value = 2 * ttail(df, abs(beta/se))

*回归系数图*
#delimit ;
dpplot beta, 
 xline(-2.520, lc(black*0.5) lp(dash))
 xline(0, lc(black*0.5) lp(solid))
 xlabel(-3(1)3)
    xtitle("Estimator", size(*0.8)) xlabel(, format(%4.1f) labsize(small))
    ytitle("Density", size(*0.8)) ylabel(, nogrid format(%4.1f) labsize(small)) 
    note("") caption("") graphregion(fcolor(white)) ;
#delimit cr

*t值图*
#delimit ;
dpplot t_value, 
 xline(-1.960, lc(black*0.5) lp(dash))
 xline(0, lc(black*0.5) lp(solid))
    xtitle("T Value", size(*0.8)) xlabel(, format(%4.1f) labsize(small))
    ytitle("Density", size(*0.8)) ylabel(, nogrid format(%4.1f) labsize(small)) 
    note("") caption("") graphregion(fcolor(white)) ;
#delimit cr

*p值和回归系数结合图*
#delimit ;
twoway (scatter p_value beta)(kdensity beta, yaxis(2)), 
 xline(-2.520, lc(black*0.5) lp(dash))
 xline(0, lc(black*0.5) lp(solid)) 
 yline(0.055, lc(black*0.5) lp(dash))
 xlabel(-3(1)3)
 xtitle("Estimator", size(*0.8)) xlabel(, format(%4.1f) labsize(small))
 ytitle("Density", size(*0.8)) ylabel(, nogrid format(%4.1f) labsize(small)) 
 ytitle("P Value", size(*0.8) axis(2)) ylabel(, nogrid format(%4.1f) labsize(small) axis(2))
 legend(r(1) order(1 "P Value" 2 "Estimator"))
 graphregion(color(white)) ;
#delimit cr


*稳健性检验*
*使用绿色全要素生产率替代污染强度*
*此处仅需汇报DID estimator即可*
reghdfe gtfp did2011 lnopen lntech lnpopulation urban structure,cluster(region)
est store wenjian1
reghdfe gtfp did2018 lnopen lntech lnpopulation urban structure,cluster(region)
est store wenjian2
reghdfe gtfp did2011 lnopen lntech lnpopulation urban structure,absorb(year) cluster(region)
est store wenjian3
reghdfe gtfp did2018 lnopen lntech lnpopulation urban structure,absorb(region year) cluster(region)
est store wenjian4
esttab wenjian1 wenjian2 wenjian3 wenjian4 using C:\中央财经大学（2022-2027）\科研\新安江流域\数据\wenjian.rtf,replace b(%12.3f) se(%12.3f) nogap compress ///
s(N r2 ar2) star(* 0.1 ** 0.05 *** 0.01)

