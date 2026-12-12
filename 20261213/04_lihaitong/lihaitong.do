* ======================================================================
* 第四篇：李海彤、赵向阳、戴鹏毅、黄勃（2026），产融数据要素共享与企业现金持有——基于“产融合作”政策的准自然实验，《会计研究》第9期，43-57页
* 实证部分的复核：先照作者公布的命令和数据复刻，再按文章逐项改动后重跑
* ssc install：reghdfe ftools ivreg2 ranktest ivreghdfe xtivreg2 psmatch2 boottest；Stata 17 及以上
* 作者的数据到中国会计学会官网下载，放在本文件夹；结果写进 result_lihaitong.csv
* 用法：把工作目录切到本文件夹，再 do 本文件
* ======================================================================
version 17
clear all
set more off
set varabbrev on
* ---------- 路径，只改这里 ----------
global data "数据.dta"                                                                // 作者附件里的数据
global city "city.dta"                                                              // 城市分组：id year city
global restored ""                                                                  // 并回少掉的观测之后的数据，只有额外检验用；用到商业数据库，不公开，留空即跳过
global out "result_lihaitong"

* ---------- 把结果写进文件的两个小程序 ----------
* put：把刚估计的一个系数记一行；num：记一个数字
cap program drop put
program define put
    args tab item dv iv coef
    if "`coef'"=="" local coef `iv'
    local b  = _b[`coef']
    local se = _se[`coef']
    local t  = `b'/`se'
    local df = e(df_r)
    if `df'>=. local df = e(N_clust)-1
    local p  = cond(`df'<., 2*ttail(`df',abs(`t')), 2*normal(-abs(`t')))
    post res ("`tab'") ("`item'") ("`dv'") ("`iv'") (`b') (`se') (`t') (`p') (e(N)) (e(r2)) (e(r2_a)) (e(N_clust))
    di as txt "R|`tab'|`item'|`dv'|`iv'|b=" %9.4f `b' "|t=" %7.2f `t' "|p=" %6.4f `p' "|N=" e(N)
end
cap program drop num
program define num
    args tab item value
    local v = `value'
    post res ("`tab'") ("`item'") ("") ("") (`v') (.) (.) (.) (.) (.) (.) (.)
    di as txt "N|`tab'|`item'|" `v'
end
cap postclose res
postfile res str24 tab str120 item str16 dv str26 iv double(b se t p N r2 r2a G) using "$out.dta", replace

global control lnsize age growth roa TobinQ leverage inshold top1 board indep webper
global fe   a(year id) keepsing
global ev   post_4 post_3 post_2 post0 post1 post2 post3 post4

*======================================================================
* 一、照作者公布的命令复刻原文的各张表（作者代码里删除数据文件的一行没有执行）
*======================================================================
use "$data", clear
xtset id year
* 原文表2 主模型
qui reghdfe cash tp, $fe
put 原文表2 1 cash tp
reghdfe cash tp $control, $fe
put 原文表2 2 cash tp
* 原文表3
qui reghdfe banklev tp $control, $fe
put 原文表3 1 banklev tp
qui reghdfe cash banklev tp $control, $fe
put 原文表3 2 cash tp
put 原文表3 2 cash banklev
qui reghdfe dcost tp $control, $fe
put 原文表3 3 dcost tp
qui reghdfe cash dcost tp $control, $fe
put 原文表3 4 cash tp
put 原文表3 4 cash dcost
* 原文表4
local k 0
foreach g in "fixedhigh==1" "fixedhigh==0" "turnoverhigh==1" "turnoverhigh==0" {
    local ++k
    qui reghdfe cash tp $control if `g', $fe
    put 原文表4 `k' cash tp
}
* 原文表5
local k 0
foreach m in dividend mgtfee {
    local ++k
    qui reghdfe `m' tp $control, $fe
    put 原文表5 `k' `m' tp
    local ++k
    qui reghdfe cash `m' tp $control, $fe
    put 原文表5 `k' cash tp
    put 原文表5 `k' cash `m'
}
* 原文表6
local k 0
foreach y in RD invest tfp absinv {
    local ++k
    qui reghdfe `y' tpcash tp cash $control, $fe
    put 原文表6 `k' `y' tpcash
}
* 原文表7 稳健性
preserve
qui xi: psmatch2 TREAT $control i.year i.provnum, neighbor(1) cal(0.001)
gen byte matched = _weight!=.
keep id year matched
tempfile psm
qui save `psm'
restore
qui merge 1:1 id year using `psm', nogen assert(3)
xtset id year
qui reghdfe cash tp $control if matched, $fe
put 原文表7 1 cash tp
qui reghdfe tp datatrade $control, a(id year)
put 原文表7 2 tp datatrade
qui xi: xtivreg2 cash $control i.year (tp=datatrade), fe r
put 原文表7 3 cash tp
num 工具变量F值 "作者的稳健标准误 KP" e(widstat)
local k 3
foreach y in adjcash cash2 cash3 Fcash {
    local ++k
    qui reghdfe `y' tp $control, $fe
    put 原文表7 `k' `y' tp
}
qui reghdfe cash tp $control localdebt govpurc, $fe
put 原文表7 8 cash tp
qui reghdfe cash tp $control, a(id provyear) keepsing
put 原文表7 9 cash tp
* 原文表8
local k 0
foreach g in "FIhigh==1" "FIhigh==0" "userhigh==1" "userhigh==0" "ctfhigh==1" "ctfhigh==0" "alliance>0" "alliance==0" "SOE==1" "SOE==0" {
    local ++k
    qui reghdfe cash tp $control if `g', $fe
    put 原文表8 `k' cash tp
}
* 附表1 事件研究
qui reghdfe cash $ev, $fe
foreach v of global ev {
    put 附表1 1 cash `v'
}
qui reghdfe cash $ev $control, $fe
foreach v of global ev {
    put 附表1 2 cash `v'
}
* 附表2 虚拟试点年份
forvalues k=1/2 {
    qui reghdfe cash faketp`k' $control, $fe
    put 附表2 `k' cash faketp`k'
}
* 附表3
global c3 lnsize age growth roa leverage inshold top1 board indep webper
qui reghdfe FTobinQ addcash $c3, $fe
put 附表3 1 FTobinQ addcash
qui reghdfe FTobinQ tpaddcash tp addcash $c3, $fe
put 附表3 2 FTobinQ tpaddcash

*======================================================================
* 二、城市分组
* city 是公司当年注册地所在的地级市，用来聚类；作者的数据没有城市名称，城市分组另外准备（见 README）
*======================================================================
qui merge 1:1 id year using "$city", nogen assert(3)
xtset id year
egen long unit = group(city TREAT)           // 同一城市的试点公司与非试点公司分开
bys id (year): gen double city1 = city[1]    // 把每家公司固定在一个城市：首次、最后一次、最常见
bys id (year): gen double city2 = city[_N]
bys id: egen double city3 = mode(city), minmode
xtset id year
* 核对：作者数据里的 6 个城市层面变量，在分出的同一城市同一年份里应当相同
foreach v in datatrade localdebt govpurc FIhigh userhigh ctfhigh {
    bys city year: egen m0 = mode(`v'), minmode
    qui count if city>0 & !mi(`v')
    local n = r(N)
    qui count if city>0 & !mi(`v') & `v'==m0
    num 正文1.4 "城市变量`v'与同城同年多数一致的占比" r(N)/`n'
    drop m0
}
bys id: egen double sdc = sd(city)
egen byte tag = tag(id)
qui count if tag & sdc>0 & !mi(sdc)
num 正文1.5 "样本里换过城市的公司数" r(N)
* 政策之后的试点观测，最大的一个城市占多少；这个城市 2023 年有多少家公司
bys city: egen long ntp = total(tp)
qui su ntp
local top = r(max)
qui count if tp==1
num 正文1.5 "试点之后的观测里最大城市的占比" `top'/r(N)
qui count if ntp==`top' & year==13
num 正文1.3 "最大的试点城市2023年的公司数" r(N)

*======================================================================
* 三、主模型只换标准误的算法（文章表2、正文1.4与1.5节）
*======================================================================
foreach c in id city unit provnum city1 city2 city3 {
    qui reghdfe cash tp $control, $fe vce(cluster `c')
    put 表2 "加控制变量 按`c'聚类" cash tp
    qui reghdfe cash tp, $fe vce(cluster `c')
    put 表2 "不加控制变量 按`c'聚类" cash tp
}
* 聚类标准误是普通标准误的几倍
qui reghdfe cash tp $control, $fe
local s0 = _se[tp]
foreach c in id city {
    qui reghdfe cash tp $control, $fe vce(cluster `c')
    num 正文1.4 "按`c'聚类的标准误是普通标准误的几倍" _se[tp]/`s0'
}
* wild cluster bootstrap：企业固定效应吸收，年份放虚拟变量
set seed 2026
foreach c in city unit {
    qui areg cash tp $control i.year, absorb(id) cluster(`c')
    qui boottest tp, reps(9999) nograph
    num 正文1.5 "wild cluster bootstrap 加控制变量 按`c' p值" r(p)
    qui areg cash tp i.year, absorb(id) cluster(`c')
    qui boottest tp, reps(9999) nograph
    num 正文1.5 "wild cluster bootstrap 不加控制变量 按`c' p值" r(p)
}
set seed 2026
foreach c in city city1 city2 city3 {
    qui areg cash tp $control i.year, absorb(id) cluster(`c')
    qui boottest tp, reps(9999) nograph
    num 正文1.5 "wild cluster bootstrap 固定城市 按`c' p值" r(p)
}

*======================================================================
* 四、平行趋势（文章表3、图1，正文第2.1节）
*======================================================================
* 每家试点公司的政策年份，用作者自己的事件期虚拟变量推出
gen e0 = cond(post_4==1,year+4,cond(post_3==1,year+3,cond(post_2==1,year+2,cond(post0==1,year,cond(post1==1,year-1,cond(post2==1,year-2,cond(post3==1,year-3,.)))))))
bys id: egen ev0 = min(e0)
gen byte batch = cond(ev0==7,1,cond(ev0==11,2,cond(TREAT==0,0,9)))   // 1 首批，2 第二批，0 从未试点
* 作者没有给政策前 5 年及更早的年份设虚拟变量，这些观测留在了基期里；补上 post_5
gen byte anyd = (post_4+post_3+post_2+post0+post1+post2+post3+post4)>0
gen byte post_5 = TREAT==1 & tp==0 & !anyd & ((!mi(ev0) & year-ev0<=-5) | (mi(ev0) & year<6))
qui count if TREAT==1 & tp==0 & !anyd
num 正文2.1 "试点公司在作者基期里的观测" r(N)
qui count if post_5
num 正文2.1 "其中政策前5年及更早" r(N)
qui count if TREAT==1
local n = r(N)
qui count if TREAT==1 & batch==1
num 正文2.1 "首批试点占试点公司观测的比例" r(N)/`n'
xtset id year
foreach c in ols id city {
    local v = cond("`c'"=="ols","","vce(cluster `c')")
    qui reghdfe cash $ev $control, $fe `v'
    foreach z of global ev {
        put 表3 "作者的做法 `c'" cash `z'
    }
    qui reghdfe cash post_5 $ev $control, $fe `v'
    foreach z in post_5 $ev {
        put 表3 "改正基期 `c'" cash `z'
    }
}
* 不合并更早的年份，逐年各设一个虚拟变量，以政策前 1 年为基期
gen ev1 = cond(TREAT==1 & mi(ev0),7,ev0)
gen rel = year-ev1 if TREAT==1
local vs ""
forvalues k=-10/6 {
    if `k'!=-1 {
        local n = cond(`k'<0,"m"+string(-`k'),"p"+string(`k'))
        gen byte r_`n' = rel==`k'
        qui count if r_`n'
        if r(N)>0 local vs "`vs' r_`n'"
    }
}
qui reghdfe cash `vs' $control, $fe vce(cluster city)
foreach z of local vs {
    put 正文2.1 "逐年 按城市聚类" cash `z'
}
* 首批试点与从未试点的公司逐年比较，以 2016 年（year=6）为基期（文章图2）
local vs ""
forvalues y=1/13 {
    gen byte d`y' = batch==1 & year==`y'
    if `y'!=6 local vs "`vs' d`y'"
}
qui reghdfe cash `vs' $control if inlist(batch,0,1), $fe vce(cluster city)
foreach z of local vs {
    local yy = 2010+real(substr("`z'",2,.))
    put 图2 "首批对从未试点 `yy'年" cash `z'
}
qui reghdfe cash tp $control if inlist(batch,0,1), $fe vce(cluster city)
put 正文2.1 "首批的平均系数" cash tp
qui reghdfe cash tp $control if inlist(batch,0,1) & year>=6, $fe vce(cluster city)
put 正文2.1 "首批的平均系数 只留2016年及以后" cash tp

*======================================================================
* 五、工具变量（正文第2.2节）
*======================================================================
qui reghdfe tp datatrade $control, a(id year) vce(cluster city)
put 正文2.2 "第一阶段 按城市聚类" tp datatrade
qui ivreghdfe cash $control (tp=datatrade), a(id year) cluster(city)
put 正文2.2 "第二阶段 按城市聚类" cash tp
num 工具变量F值 "按城市聚类 KP" e(widstat)

*======================================================================
* 六、稳健性检验按城市聚类（文章表4）
*======================================================================
qui reghdfe cash tp $control if matched, $fe vce(cluster city)
put 表4 "PSM后再回归" cash tp
foreach y in adjcash cash2 cash3 Fcash {
    qui reghdfe `y' tp $control, $fe vce(cluster city)
    put 表4 "替换因变量" `y' tp
}
qui reghdfe cash tp $control localdebt govpurc, $fe vce(cluster city)
put 表4 "控制另外两项政策" cash tp
qui reghdfe cash tp $control, a(id provyear) keepsing vce(cluster city)
put 表4 "省份乘年份固定效应" cash tp
forvalues k=1/2 {
    qui reghdfe cash faketp`k' $control, $fe vce(cluster city)
    put 表4 "虚拟试点年份" cash faketp`k'
}

*======================================================================
* 七、首批试点公司在 2021 年以后少了多少（正文第1.2节）
*======================================================================
xtset id year
gen byte gone = mi(F.cash) if year==10       // year=10 是 2020 年
foreach b in 1 2 0 {
    local s = cond(`b'==1,"首批",cond(`b'==2,"第二批","非试点"))
    qui count if year==10 & batch==`b'
    num 正文1.2 "`s' 2020年的公司数" r(N)
    qui count if gone==1 & batch==`b'
    num 正文1.2 "`s' 2021年不在数据里的公司数" r(N)
}

*======================================================================
* 八、额外检验：把少掉的首批试点公司并回去（文章表5），没有这个数据文件就跳过
*======================================================================
cap confirm file "$restored"
if _rc==0 & "$restored"!="" {
    use "$restored", clear
    foreach g in 0 1 {
        local s = cond(`g'==0,"作者的样本","并回之后")
        qui reghdfe cash tp $control if grp<=`g', $fe
        put 表5 "`s' 作者的标准误" cash tp
        qui reghdfe cash tp $control if grp<=`g', $fe vce(cluster city)
        put 表5 "`s' 按城市聚类" cash tp
    }
}
else di as txt "没有并回观测之后的数据，跳过第八部分"
postclose res

*======================================================================
* 九、与原文印出的数字逐个比对（系数取四位小数、t 值取两位，另比观测数与 R2）
*======================================================================
use "$out.dta", clear
keep if ustrpos(tab,"原文表")==1 | ustrpos(tab,"附表")==1
tempfile mine
qui save `mine'
clear
input str12 tab str4 item str26 iv double(pb pt) long pN double pr2
"原文表2" "1" "tp" -0.0411 -7.07 39019 0.6727
"原文表2" "2" "tp" -0.0259 -4.65 39019 0.7028
"原文表3" "1" "tp" 0.0088 3.14 39019 0.7147
"原文表3" "2" "tp" -0.0240 -4.35 39019 0.7060
"原文表3" "2" "banklev" -0.2048 -19.19 39019 0.7060
"原文表3" "3" "tp" -0.0035 -2.14 35304 0.6548
"原文表3" "4" "tp" -0.0166 -3.26 35304 0.6979
"原文表3" "4" "dcost" 0.4661 26.61 35304 0.6979
"原文表4" "1" "tp" -0.0069 -1.41 19507 0.6902
"原文表4" "2" "tp" -0.0343 -3.50 19512 0.7435
"原文表4" "3" "tp" -0.0033 -0.58 19664 0.7269
"原文表4" "4" "tp" -0.0353 -3.58 19355 0.7447
"原文表5" "1" "tp" 0.1143 3.17 39019 0.2465
"原文表5" "2" "tp" -0.0256 -4.60 39019 0.7029
"原文表5" "2" "dividend" -0.0025 -3.01 39019 0.7029
"原文表5" "3" "tp" -0.0041 -4.87 39019 0.7384
"原文表5" "4" "tp" -0.0250 -4.50 39019 0.7031
"原文表5" "4" "mgtfee" 0.2065 5.83 39019 0.7031
"原文表6" "1" "tpcash" 0.0182 15.07 39019 0.7967
"原文表6" "2" "tpcash" 0.0056 2.41 39019 0.4761
"原文表6" "3" "tpcash" 0.0394 1.89 35578 0.9263
"原文表6" "4" "tpcash" -0.0120 -1.91 32463 0.2184
"原文表7" "1" "tp" -0.0196 -2.74 22409 0.7198
"原文表7" "2" "datatrade" 0.0909 18.05 38772 0.6888
"原文表7" "3" "tp" -0.4364 -6.60 38772 0.0089
"原文表7" "4" "tp" -0.0191 -3.39 39019 0.6628
"原文表7" "5" "tp" -0.0096 -4.98 39019 0.6461
"原文表7" "6" "tp" -0.0079 -3.90 39019 0.7028
"原文表7" "7" "tp" -0.0173 -3.59 36868 0.7046
"原文表7" "8" "tp" -0.0184 -3.28 39019 0.7037
"原文表7" "9" "tp" -0.0120 -1.91 39019 0.7090
"原文表8" "1" "tp" -0.0241 -3.05 17729 0.7362
"原文表8" "2" "tp" 0.0045 0.43 12313 0.7122
"原文表8" "3" "tp" -0.0290 -3.74 18596 0.7551
"原文表8" "4" "tp" -0.0034 -0.24 9705 0.7184
"原文表8" "5" "tp" -0.0219 -1.98 10594 0.6875
"原文表8" "6" "tp" -0.0360 -3.70 10859 0.6066
"原文表8" "7" "tp" 0.0106 0.92 5264 0.7538
"原文表8" "8" "tp" -0.0249 -3.91 33755 0.7229
"原文表8" "9" "tp" -0.0034 -0.49 13433 0.6478
"原文表8" "10" "tp" -0.0400 -5.17 25586 0.7146
"附表1" "1" "post_4" 0.0107 0.98 39019 0.6729
"附表1" "1" "post_3" -0.0074 -0.69 39019 0.6729
"附表1" "1" "post_2" -0.0059 -0.56 39019 0.6729
"附表1" "1" "post0" -0.0283 -2.83 39019 0.6729
"附表1" "1" "post1" -0.0367 -3.75 39019 0.6729
"附表1" "1" "post2" -0.0379 -3.88 39019 0.6729
"附表1" "1" "post3" -0.0504 -4.56 39019 0.6729
"附表1" "1" "post4" -0.0702 -6.92 39019 0.6729
"附表1" "2" "post_4" 0.0110 1.06 39019 0.7029
"附表1" "2" "post_3" -0.0043 -0.42 39019 0.7029
"附表1" "2" "post_2" -0.0038 -0.38 39019 0.7029
"附表1" "2" "post0" -0.0182 -1.91 39019 0.7029
"附表1" "2" "post1" -0.0199 -2.13 39019 0.7029
"附表1" "2" "post2" -0.0212 -2.28 39019 0.7029
"附表1" "2" "post3" -0.0364 -3.46 39019 0.7029
"附表1" "2" "post4" -0.0450 -4.65 39019 0.7029
"附表2" "1" "faketp1" 0.0040 0.74 39019 0.7026
"附表2" "2" "faketp2" 0.0105 1.87 39019 0.7026
"附表3" "1" "addcash" -0.3383 -2.10 34977 0.2569
"附表3" "2" "tpaddcash" 1.4299 3.75 34977 0.2574
end
merge 1:1 tab item iv using `mine', keep(1 3)
gen byte ok = _merge==3 & abs(real(string(b,"%12.4f"))-pb)<1e-6 & abs(real(string(t,"%12.2f"))-pt)<1e-6 & N==pN & (mi(pr2) | abs(real(string(r2,"%12.4f"))-pr2)<1e-6)
qui count
di as txt "比对的系数 " r(N) " 个"
qui count if !ok
di as txt "四舍五入后有任何一项不同的 " r(N) " 个"
list tab item iv pb b pt t pN N pr2 r2 if !ok, noobs
use "$out.dta", clear
export delimited using "$out.csv", replace
