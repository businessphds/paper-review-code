* ======================================================================
* 第三篇：李心武、沈家艳、李哲（2026），企业创新信息披露模式与分析师预测——基于BERT模型的证据，《会计研究》第9期，30-42页
* 实证部分的复核：先照作者公布的命令和数据复刻，再按文章逐项改动后重跑
* ssc install：reghdfe ftools ivreg2 ranktest ivreghdfe；Stata 17 及以上
* 作者的数据到中国会计学会官网下载，放在本文件夹；结果写进 result_lixinwu.csv
* 用法：把工作目录切到本文件夹，再 do 本文件
* ======================================================================
version 17
clear all
set more off
set varabbrev on
* ---------- 路径，只改这里 ----------
global firm "Data_Firm_Level.dta"                                                   // 作者附件里的公司层面数据
global analyst "Data_Analyst_Level.dta"                                             // 作者附件里的分析师层面数据
global restored ""                                                                  // 并回少掉的观测之后的数据，只有额外检验用；用到商业数据库，不公开，留空即跳过
global out "result_lixinwu"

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

global ctrl Sizew Levw roaw Cfow Loss EPS_SDw Intanw Firmagew InsRatiow ChairAgew ChairGender Indepw Boardw Marketw Ln_Gdpw
global fe   a(year ind)
global cl   vce(cluster id) keepsingletons
global x    Inno_Washing

*======================================================================
* 一、照作者公布的命令复刻原文的各张表
*======================================================================
use "$firm", clear
* 原文表3 主模型
reghdfe Coverage $x $ctrl, $fe $cl
put 原文表3 1 Coverage $x
reghdfe Ferror $x $ctrl, $fe $cl
put 原文表3 2 Ferror $x
* 原文表4
qui reghdfe InnoInquiry $x $ctrl, $fe $cl
put 原文表4 1 InnoInquiry $x
qui reghdfe AnaUncertain $x $ctrl, $fe $cl
put 原文表4 2 AnaUncertain $x
* 原文表5
local k 0
foreach g in "more_site_visit 0 1" "high_private 1 0" {
    tokenize `g'
    foreach y in Coverage Ferror {
        foreach v in `2' `3' {
            local ++k
            qui reghdfe `y' $x $ctrl if `1'==`v', $fe $cl
            put 原文表5 `k' `y' $x
        }
    }
}
* 原文表7
qui reghdfe Optimism $x $ctrl, $fe $cl
put 原文表7 1 Optimism $x
qui reghdfe Divergency $x $ctrl, $fe $cl
put 原文表7 2 Divergency $x
* 原文表8
local k 0
foreach v in high_emp_edu high_emp_tech {
    foreach y in Coverage Ferror {
        foreach g in 1 0 {
            local ++k
            qui reghdfe `y' $x $ctrl if `v'==`g', $fe $cl
            put 原文表8 `k' `y' $x
        }
    }
}
* 附表A2 A栏 工具变量；另记 Kleibergen-Paap F 值（KP）与 Cragg-Donald F 值（CD）
local k 0
foreach y in Coverage Ferror {
    local ++k
    qui reghdfe $x InnoProtect_Region $ctrl if !mi(`y'), $fe $cl
    put 附表A2A `k' $x InnoProtect_Region
    local ++k
    qui ivreghdfe `y' ($x=InnoProtect_Region) $ctrl, $fe cluster(id)
    put 附表A2A `k' `y' $x
    num 工具变量F值 "`y' 一个工具变量 KP" e(widstat)
    num 工具变量F值 "`y' 一个工具变量 CD" e(cdf)
}
* 附表A2 B栏 高维固定效应
local k 0
foreach a in "year#prov ind" "year#ind year#prov" {
    foreach y in Coverage Ferror {
        local ++k
        qui reghdfe `y' $x $ctrl, a(`a') $cl
        put 附表A2B `k' `y' $x
    }
}
* 附表A3 A栏 匹配与熵平衡，权重是作者给的
local k 0
foreach y in Coverage Ferror {
    local ++k
    qui reghdfe `y' $x $ctrl if _weight!=., $fe $cl
    put 附表A3A `k' `y' $x
}
foreach y in Coverage Ferror {
    local ++k
    qui reghdfe `y' $x $ctrl [pweight=_webal], $fe $cl
    put 附表A3A `k' `y' $x
}
* 附表A3 B栏 处理效应模型；作者把取值 -1 到 1 的自变量直接放进 probit，Stata 把所有不等于 0 的取值都当成 1
local k 1
foreach y in Coverage Ferror {
    preserve
    qui drop if mi(`y')
    qui xi: meprobit $x Exclusive_Restrict $ctrl i.year i.ind, vce(cluster id)
    put 附表A3B `k' $x Exclusive_Restrict
    qui count if e(sample) & $x!=0
    num 处理效应模型 "`y' 自变量不等于0、被当成1的占比" r(N)/e(N)
    qui predict y_hat, xb
    gen IMR = normalden(y_hat)/normal(y_hat)
    local ++k
    qui reghdfe `y' $x $ctrl IMR, $fe $cl
    put 附表A3B `k' `y' $x
    put 附表A3B `k' `y' IMR
    local ++k
    restore
}
* 附表A4 三阶段最小二乘与变量误差法
local k 0
foreach y in Coverage Ferror {
    local ++k
    qui xi: reg3 (`y' = $x $ctrl i.year i.ind) ($x = $ctrl InnoRank InnoProtect_Region i.year i.ind)
    put 附表A4 `k' `y' $x "`y':$x"
}
foreach y in Coverage Ferror {
    local ++k
    preserve
    qui drop if mi(`y')
    qui xi: eivreg `y' $x $ctrl i.year i.ind, reliab($x 0.7)
    put 附表A4 `k' `y' $x
    restore
}
* 附表A5 替换变量
local k 0
foreach v in Inno_Washing_Alter1 Inno_Washing_Alter2 Inno_Washing_Alter3 {
    foreach y in Coverage Ferror {
        local ++k
        qui reghdfe `y' `v' $ctrl, $fe $cl
        put 附表A5A `k' `y' `v'
    }
}
local k 0
foreach y in Coverage_Alter Ferror_Alter {
    local ++k
    qui reghdfe `y' $x $ctrl, $fe $cl
    put 附表A5B `k' `y' $x
}
* 附表A6 剔除样本、增加控制变量
local k 0
foreach c in `"year!=2015 & year!=2008"' `"year<2020"' `"!regexm(city,"北京|天津|上海|重庆")"' {
    foreach y in Coverage Ferror {
        local ++k
        qui reghdfe `y' $x $ctrl if `c', $fe $cl
        put 附表A6A `k' `y' $x
    }
}
foreach s in "附表A6B Inno_Talk DisRate KV" "附表A6C Abs_Dis Green_Washing" {
    gettoken tab vs : s
    local k 0
    foreach v of local vs {
        foreach y in Coverage Ferror {
            local ++k
            qui reghdfe `y' $x `v' $ctrl, $fe $cl
            put `tab' `k' `y' $x
            put `tab' `k' `y' `v'
        }
    }
}
* 原文表6 分析师层面
use "$analyst", clear
local k 0
foreach g in star_ana more_exp high_edu female {
    foreach v in 0 1 {
        local ++k
        qui reghdfe Ana_Ferror $x $ctrl if `g'==`v', $fe $cl
        put 原文表6 `k' Ana_Ferror $x
    }
}

*======================================================================
* 二、创新语句占比里的 0（文章表2）
*======================================================================
use "$firm", clear
gen byte id8 = id>=1e7                       // 编号是 8 位数的公司
bys id: gen byte firm1 = _n==1
foreach g in 1 0 {
    local s = cond(`g'==1,"编号8位数","编号不到8位数")
    qui count if firm1 & id8==`g'
    num 表2 "`s' 公司数" r(N)
    qui count if id8==`g'
    num 表2 "`s' 观测数" r(N)
    qui count if id8==`g' & Inno_Talk>0
    num 表2 "`s' 创新语句占比大于0的观测" r(N)
    qui count if id8==`g' & Inno_Washing>1e-6
    num 表2 "`s' 自变量大于0的观测" r(N)
}
tab year id8 if Inno_Talk>0
preserve
collapse (max) a=id8 (min) b=id8, by(ind year)
qui count
num 正文1.3 "行业年度总数" r(N)
qui count if a!=b
num 正文1.3 "两类公司都有的行业年度" r(N)
restore

*======================================================================
* 三、把自变量拆成“说”与“做”两部分
* 自变量 = 说的标准化值 - 做的标准化值。作者没有公布做的那一项，用公布的数据倒推：
*   1. 说的标准化值 = c × 创新语句占比，c 在同行业同年度内相同；
*   2. 做为 0 的公司，替换版自变量（Alter1、Alter2）除以占比正好等于 c，所以取组内最大的比值作为 c；
*   3. 做的标准化值 = 说的标准化值 - 自变量（用没有缩尾的 Alter1，见第五部分）。
*======================================================================
gen double r1 = Inno_Washing_Alter1/Inno_Talk if Inno_Talk>0
gen double r2 = Inno_Washing_Alter2/Inno_Talk if Inno_Talk>0
gen double r0 = max(r1,r2)
bys ind year: egen double c0 = max(r0)
bys ind year: egen double mt = max(Inno_Talk)
replace c0 = 1/mt if Inno_Talk>0 & c0<=0
gen double talk = cond(Inno_Talk>0, c0*Inno_Talk, 0)
gen double walk = talk - Inno_Washing_Alter1
su talk walk
gen byte all   = 1
gen byte short = id8==0                      // 剔除创新语句占比恒为 0 的公司
* 按正文写的百分位排名重算
bys ind year id8: egen double rt = rank(Inno_Talk)
bys ind year id8: egen double rw = rank(walk)
bys ind year id8: gen  double nn = _N
gen double pt = (rt-.5)/nn
gen double pw = (rw-.5)/nn

* 文章表3，及正文1.6节的几种换法
foreach y in Coverage Ferror {
    foreach s in all short {
        qui reghdfe `y' $x $ctrl if `s', $fe $cl
        put 表3 "`s' 原自变量" `y' $x
        qui reghdfe `y' talk walk $ctrl if `s', $fe $cl
        put 表3 "`s' 说与做分开" `y' talk
        put 表3 "`s' 说与做分开" `y' walk
        qui test talk = -walk
        num 表3 "`s' `y' 说等于负的做 的检验p值" r(p)
        * 企业与年份固定效应
        qui reghdfe `y' $x $ctrl if `s', a(id year) vce(cluster id)
        put 正文1.6 "`s' 原自变量 企业固定效应" `y' $x
        qui reghdfe `y' talk walk $ctrl if `s', a(id year) vce(cluster id)
        put 正文1.6 "`s' 说与做分开 企业固定效应" `y' talk
        put 正文1.6 "`s' 说与做分开 企业固定效应" `y' walk
    }
    qui reghdfe `y' pt pw $ctrl if short, $fe $cl
    put 正文1.6 "short 百分位排名" `y' pt
    put 正文1.6 "short 百分位排名" `y' pw
}
* 文章图1：同行业同年度内按说了多少分五组，控制做
bys ind year id8: egen double rq = rank(talk)
gen byte q5 = min(5,1+floor(5*(rq-.5)/nn)) if short
foreach y in Coverage Ferror {
    qui reghdfe `y' ib1.q5 walk $ctrl if short, $fe $cl
    forvalues k=2/5 {
        put 图1 "第`k'组" `y' q5 `k'.q5
    }
}

*======================================================================
* 四、内生性检验：工具变量的强弱，剔除恒为 0 的公司之后（文章表4、正文第2节）
*======================================================================
foreach y in Coverage Ferror {
    qui ivreghdfe `y' $ctrl ($x=InnoProtect_Region InnoRank), $fe cluster(id)
    num 工具变量F值 "`y' 两个工具变量 KP" e(widstat)
    foreach a in "year#prov ind" "year#ind year#prov" {
        qui reghdfe `y' $x $ctrl if short, a(`a') $cl
        put 正文2 "short 高维固定效应 `a'" `y' $x
    }
    qui reghdfe `y' $x $ctrl if short & _weight!=., $fe $cl
    put 正文2 "short PSM" `y' $x
    qui reghdfe `y' $x $ctrl [pweight=_webal] if short, $fe $cl
    put 正文2 "short 熵平衡" `y' $x
}

*======================================================================
* 五、稳健性检验（文章表5-表7、正文第3节）
*======================================================================
* 研发投入换成专利申请数：换过的变量与没有缩尾的主模型自变量是同一列数
gen byte same = abs(Inno_Washing_Alter1-Inno_Washing)<1e-6
qui su Inno_Washing
local top = r(max)
num 表6 "主模型自变量的上限" `top'
qui count if same
num 表6 "换成专利申请数后完全相同的观测" r(N)
qui count if !same
num 表6 "不同的观测" r(N)
qui count if !same & abs(Inno_Washing-`top')<1e-6
num 表6 "不同的观测里自变量等于上限的" r(N)
qui count if abs(Inno_Washing_Alter2-Inno_Washing)<1e-6
num 表6 "换成发明专利数后完全相同的观测" r(N)
* 剔除疫情年份：数据按自变量的年份标记，因变量都是下一年的
foreach y in Coverage Ferror {
    qui reghdfe `y' $x $ctrl if year<2020, $fe $cl
    put 表7 论文 `y' $x
    qui reghdfe `y' $x $ctrl if year<2019, $fe $cl
    put 表7 改正后 `y' $x
}
* 与预测误差有关的 12 项稳健性，剔除恒为 0 的公司之后再跑一遍（文件末尾数出还有几项显著）
foreach v in Inno_Washing_Alter1 Inno_Washing_Alter2 Inno_Washing_Alter3 {
    qui reghdfe Ferror `v' $ctrl if short, $fe $cl
    put 正文3 "short 替换自变量" Ferror `v'
}
qui reghdfe Ferror_Alter $x $ctrl if short, $fe $cl
put 正文3 "short 替换因变量" Ferror_Alter $x
qui reghdfe Ferror $x $ctrl if short & year!=2015 & year!=2008, $fe $cl
put 正文3 "short 剔除股灾年份" Ferror $x
qui reghdfe Ferror $x $ctrl if short & year<2020, $fe $cl
put 正文3 "short 剔除疫情年份" Ferror $x
qui reghdfe Ferror $x $ctrl if short & !regexm(city,"北京|天津|上海|重庆"), $fe $cl
put 正文3 "short 剔除直辖市" Ferror $x
foreach v in Inno_Talk DisRate KV Abs_Dis Green_Washing {
    qui reghdfe Ferror $x `v' $ctrl if short, $fe $cl
    put 正文3 "short 控制`v'" Ferror $x
}

*======================================================================
* 六、额外检验：把少掉的观测并回去（文章表8），没有这个数据文件就跳过
*======================================================================
cap confirm file "$restored"
if _rc==0 & "$restored"!="" {
    use "$restored", clear
    foreach y in Coverage Ferror {
        foreach g in 0 1 {
            local s = cond(`g'==0,"作者的样本","并回之后")
            qui reghdfe `y' $x $ctrl if grp<=`g', $fe $cl
            put 表8 "`s'" `y' $x
        }
    }
}
else di as txt "没有并回观测之后的数据，跳过第六部分"
postclose res

*======================================================================
* 七、与原文印出的数字逐个比对（系数与 t 值都取到小数点后三位，另比观测数）
*======================================================================
use "$out.dta", clear
keep if ustrpos(tab,"原文表")==1 | ustrpos(tab,"附表")==1
tempfile mine
qui save `mine'
clear
input str12 tab str4 item str26 iv double(pb pt) long pN
"原文表3" "1" "Inno_Washing" -0.193 -5.447 17221
"原文表3" "2" "Inno_Washing" 0.008 3.783 14787
"原文表4" "1" "Inno_Washing" 0.18 2.144 17221
"原文表4" "2" "Inno_Washing" 0.021 1.964 11760
"原文表5" "1" "Inno_Washing" -0.606 -9.994 4113
"原文表5" "2" "Inno_Washing" -0.182 -4.495 9409
"原文表5" "3" "Inno_Washing" 0.022 4.63 3451
"原文表5" "4" "Inno_Washing" 0.004 1.381 8231
"原文表5" "5" "Inno_Washing" -0.184 -4.327 6927
"原文表5" "6" "Inno_Washing" -0.137 -3.088 6931
"原文表5" "7" "Inno_Washing" 0.007 3.862 6444
"原文表5" "8" "Inno_Washing" 0.006 1.475 6236
"原文表6" "1" "Inno_Washing" 0.002 2.307 154597
"原文表6" "2" "Inno_Washing" 0.0 0.022 1538
"原文表6" "3" "Inno_Washing" 0.003 2.92 76528
"原文表6" "4" "Inno_Washing" 0.001 1.308 79607
"原文表6" "5" "Inno_Washing" 0.002 2.575 131235
"原文表6" "6" "Inno_Washing" 0.001 0.461 24900
"原文表6" "7" "Inno_Washing" 0.003 3.391 91589
"原文表6" "8" "Inno_Washing" 0.001 0.471 64546
"原文表7" "1" "Inno_Washing" 0.008 3.432 14787
"原文表7" "2" "Inno_Washing" 0.021 2.055 10984
"原文表8" "1" "Inno_Washing" -0.226 -5.021 9296
"原文表8" "2" "Inno_Washing" -0.124 -2.333 7925
"原文表8" "3" "Inno_Washing" 0.011 3.783 8022
"原文表8" "4" "Inno_Washing" 0.005 1.461 6765
"原文表8" "5" "Inno_Washing" -0.245 -5.348 8750
"原文表8" "6" "Inno_Washing" -0.128 -2.644 8471
"原文表8" "7" "Inno_Washing" 0.011 3.946 7576
"原文表8" "8" "Inno_Washing" 0.005 1.568 7211
"附表A2A" "1" "InnoProtect_Region" -0.002 -2.434 17221
"附表A2A" "2" "Inno_Washing" -4.028 -2.212 17221
"附表A2A" "3" "InnoProtect_Region" -0.002 -2.117 14786
"附表A2A" "4" "Inno_Washing" 0.195 1.868 14786
"附表A2B" "1" "Inno_Washing" -0.191 -5.373 17221
"附表A2B" "2" "Inno_Washing" 0.009 3.771 14787
"附表A2B" "3" "Inno_Washing" -0.181 -4.934 17221
"附表A2B" "4" "Inno_Washing" 0.006 2.754 14787
"附表A3A" "1" "Inno_Washing" -0.229 -5.522 8511
"附表A3A" "2" "Inno_Washing" 0.01 3.304 7304
"附表A3A" "3" "Inno_Washing" -0.209 -5.586 17221
"附表A3A" "4" "Inno_Washing" 0.006 2.4 14787
"附表A3B" "1" "Exclusive_Restrict" -0.132 -3.931 17067
"附表A3B" "2" "Inno_Washing" -0.194 -5.437 17221
"附表A3B" "2" "IMR" -0.036 -0.34 17221
"附表A3B" "3" "Exclusive_Restrict" -0.118 -3.373 14494
"附表A3B" "4" "Inno_Washing" 0.007 3.291 14787
"附表A3B" "4" "IMR" -0.028 -4.673 14787
"附表A4" "1" "Inno_Washing" -3.597 -7.405 17221
"附表A4" "2" "Inno_Washing" 0.154 4.28 14787
"附表A4" "3" "Inno_Washing" -0.348 -10.175 17221
"附表A4" "4" "Inno_Washing" 0.015 4.262 13291
"附表A5A" "1" "Inno_Washing_Alter1" -0.19 -5.414 17221
"附表A5A" "2" "Inno_Washing_Alter1" 0.008 3.741 14787
"附表A5A" "3" "Inno_Washing_Alter2" -0.088 -2.48 16947
"附表A5A" "4" "Inno_Washing_Alter2" 0.007 3.592 14607
"附表A5A" "5" "Inno_Washing_Alter3" -0.216 -5.882 17214
"附表A5A" "6" "Inno_Washing_Alter3" 0.009 4.13 14787
"附表A5B" "1" "Inno_Washing" -0.224 -5.101 17221
"附表A5B" "2" "Inno_Washing" 0.005 1.955 13483
"附表A6A" "1" "Inno_Washing" -0.2 -5.576 15420
"附表A6A" "2" "Inno_Washing" 0.009 3.762 13414
"附表A6A" "3" "Inno_Washing" -0.178 -4.996 15429
"附表A6A" "4" "Inno_Washing" 0.006 2.786 13016
"附表A6A" "5" "Inno_Washing" -0.217 -5.525 13756
"附表A6A" "6" "Inno_Washing" 0.009 3.473 11773
"附表A6B" "1" "Inno_Washing" -0.543 -11.444 17221
"附表A6B" "2" "Inno_Washing" 0.018 5.591 14787
"附表A6B" "1" "Inno_Talk" 1.165 10.13 17221
"附表A6B" "2" "Inno_Talk" -0.031 -4.416 14787
"附表A6B" "3" "Inno_Washing" -0.313 -8.108 13090
"附表A6B" "4" "Inno_Washing" 0.008 2.689 11262
"附表A6B" "3" "DisRate" -0.252 -13.894 13090
"附表A6B" "4" "DisRate" 0.016 10.346 11262
"附表A6B" "5" "Inno_Washing" -0.164 -4.77 17091
"附表A6B" "6" "Inno_Washing" 0.008 3.548 14687
"附表A6B" "5" "KV" -0.988 -24.784 17091
"附表A6B" "6" "KV" 0.021 6.357 14687
"附表A6C" "1" "Inno_Washing" -0.194 -5.443 17106
"附表A6C" "2" "Inno_Washing" 0.009 3.794 14721
"附表A6C" "1" "Abs_Dis" 0.608 5.424 17106
"附表A6C" "2" "Abs_Dis" 0.005 0.446 14721
"附表A6C" "3" "Inno_Washing" -0.183 -4.722 11511
"附表A6C" "4" "Inno_Washing" 0.008 3.089 10003
"附表A6C" "3" "Green_Washing" 0.012 2.499 11511
"附表A6C" "4" "Green_Washing" -0.001 -1.87 10003
end
merge 1:1 tab item iv using `mine', keep(1 3)
gen byte ok = _merge==3 & abs(real(string(b,"%12.3f"))-pb)<1e-6 & abs(real(string(t,"%12.3f"))-pt)<1e-6 & N==pN
qui count
di as txt "比对的系数 " r(N) " 个"
qui count if !ok
di as txt "四舍五入后有任何一项不同的 " r(N) " 个"
list tab item iv pb b pt t pN N if !ok, noobs
use "$out.dta", clear
qui count if tab=="正文3"
local n = r(N)
qui count if tab=="正文3" & p<.1 & b>0
di as txt "剔除创新语句占比恒为 0 的公司之后，与预测误差有关的 `n' 项稳健性里还显著的 " r(N) " 项"
export delimited using "$out.csv", replace
