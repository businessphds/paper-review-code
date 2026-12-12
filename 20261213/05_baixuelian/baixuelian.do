* ======================================================================
* 第五篇：白雪莲等（2026），普惠化生成式人工智能与资本市场定价效率——基于投资者信息处理的视角，《会计研究》第9期，58-70页
* 实证部分的复核：先照作者公布的命令和数据复刻，再按文章逐项改动后重跑
* ssc install：reghdfe ftools ivreg2 ranktest ivreghdfe；Stata 17 及以上
* 作者的数据到中国会计学会官网下载，放在本文件夹；结果写进 result_baixuelian.csv
* 用法：把工作目录切到本文件夹，再 do 本文件
* ======================================================================
version 17
clear all
set more off
set varabbrev on
* ---------- 路径，只改这里 ----------
global main "主数据.dta"                                                               // 作者附件里的主数据
global group "分组检验数据.dta"                                                           // 作者附件
global pub "公开信息相似度检验数据.dta"                                                        // 作者附件
global pead "PEAD数据.dta"                                                            // 作者附件
global noise "噪音交易数据.dta"                                                           // 作者附件
global het "异质性分析数据.dta"                                                            // 作者附件
global posts "posts.dta"                                                            // 股吧帖子总量：code qdate post comment
global postgroup "postgroup.dta"                                                    // 只有帖子数分组：code qdate b100；有 posts 时用不到
global industry "industry.dta"                                                      // 行业大类代码：code qdate ind，如 C39
global out "result_baixuelian"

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

global c  Size Lev ROA CFO Fixed Growth Listage Share MB AbTurn AI_Concept
global o  absorb(code qdate) vce(cluster code)
global oq absorb(code q100) vce(cluster code)

*======================================================================
* 一、照作者公布的命令复刻原文与附录的各张表
*======================================================================
use "$main", clear
qui destring drop_vol_tail_3pct major_shock major_shock_or_next, replace
* 原文表3 主模型
qui reghdfe SYN AI_use, $o
put 原文表3 1 SYN AI_use
reghdfe SYN AI_use $c, $o
foreach v in AI_use $c {
    put 原文表3 2 SYN `v'
}
* 附表1 熵平衡，附表2 工具变量
qui reghdfe SYN AI_use $c [pweight=ebal_w_final] if !missing(ebal_w_final), $o
put 附表1 1 SYN AI_use
qui reghdfe AI_use IV $c, $o
put 附表2 1 AI_use IV
qui ivreghdfe SYN $c (AI_use=IV), absorb(code qdate) cluster(code)
put 附表2 2 SYN AI_use
* 附表3 控制投资者关注度与信息挖掘
local k 0
foreach z in "SVI" "HQ_Non_AI" "SVI HQ_Non_AI" {
    local ++k
    qui reghdfe SYN AI_use $c `z' if alt_common_sample==1, $o
    put 附表3 `k' SYN AI_use
}
* 附表4 剔除样本，附表5 替换变量
local k 0
foreach z in "major_shock==0" "major_shock_or_next==0" "drop_vol_tail_3pct==0" {
    local ++k
    qui reghdfe SYN AI_use $c if `z', $o
    put 附表4 `k' SYN AI_use
}
qui reghdfe SYN ln_AI_use $c, $o
put 附表5 1 SYN ln_AI_use
qui reghdfe SYN AI_use_strict $c, $o
put 附表5 2 SYN AI_use_strict
qui reghdfe SYN1 AI_use $c, $o
put 附表5 3 SYN1 AI_use
* 原文表4 信息环境分组
use "$group", clear
qui destring HighAna Highnews_50 LowRead HighDisp, replace
local k 0
foreach g in "HighAna==1" "HighAna==0" "Highnews_50==1" "Highnews_50==0" "LowRead==0" "LowRead==1" "HighDisp==1" "HighDisp==0" {
    local ++k
    qui reghdfe SYN AI_use $c if `g', $o
    put 原文表4 `k' SYN AI_use
}
* 原文表5 与公开资讯的差异
use "$pub", clear
qui reghdfe SYN AI_use NTPubDiff_top3 AI_use_X_NTPubDiff_top3 $c, $o
foreach v in AI_use NTPubDiff_top3 AI_use_X_NTPubDiff_top3 {
    put 原文表5 1 SYN `v'
}
* 原文表6 盈余公告，附表9 坏消息，附表10 可读性
use "$pead", clear
qui destring LowRead Bad, replace
global ue  UE AI_use UEAI_use AbTurn_q UEAbTurn_q
global bad abs_Z_UE AI_use abs_Z_UEAI_use Bad Badabs_Z_UE BadAI_use Badabs_Z_UEAI_use AbTurn_q abs_Z_UEAbTurn_q
local k 0
foreach y in CAR_0_1 CAR_2_60 {
    local ++k
    qui reghdfe `y' $ue $c if sample_P6==1, $o
    foreach v of global ue {
        put 原文表6 `k' `y' `v'
    }
}
local k 0
foreach y in CAR_2_60 CAR_3_60 {
    local ++k
    qui reghdfe `y' $bad $c if sample_A9==1, $o
    put 附表9 `k' `y' Badabs_Z_UEAI_use
}
local k 0
foreach g in 1 0 {
    local ++k
    qui reghdfe CAR_2_60 $ue $c if complete_CAR_2_60==1 & LowRead==`g', $o
    put 附表10 `k' CAR_2_60 UEAI_use
}
* 附表11 噪音交易
use "$noise", clear
qui reghdfe Noise AI_use $c, $o
put 附表11 1 Noise AI_use
qui reghdfe SYN Noise $c, $o
put 附表11 2 SYN Noise
qui reghdfe SYN AI_use Noise $c, $o
put 附表11 3 SYN AI_use
put 附表11 3 SYN Noise
* 原文表7 异质性
use "$het", clear
qui destring HighAIAccess PostPolicy3Q, replace
local k 0
foreach g in "HighRetail==1" "HighRetail==0" "HighAIAccess==1" "HighAIAccess==0" "PostPolicy3Q==0" "PostPolicy3Q==1" {
    local ++k
    qui reghdfe SYN AI_use $c if `g', $o
    put 原文表7 `k' SYN AI_use
}

*======================================================================
* 二、股吧帖子总量
* lnpost 是帖子总量的对数；q100 是季度乘帖子数 100 组（每个季度里按帖子数把公司分成 100 组）
* 有 $posts（code qdate post comment）就全部计算；只有 $postgroup（code qdate b100）就只用 q100
*======================================================================
local has 0
cap confirm file "$posts"
if _rc==0 & "$posts"!="" local has 2
else {
    cap confirm file "$postgroup"
    if _rc==0 & "$postgroup"!="" local has 1
}
global has `has'
if $has==0 di as err "没有帖子总量的数据，下面各部分里与帖子总量有关的列都跳过"
use "$main", clear
if $has==2 {
    qui merge 1:1 code qdate using "$posts", keep(1 3) nogen keepusing(post)
    bys qdate: egen double rp = rank(post)
    bys qdate: gen double np = _N
    gen int b100 = min(100,1+floor(100*(rp-.5)/np))
}
if $has==1 qui merge 1:1 code qdate using "$postgroup", keep(1 3) nogen keepusing(b100)
if $has>=1 {
    egen long q100 = group(qdate b100)
    keep code qdate q100
    tempfile g100
    qui save `g100'
    global g100 `g100'
}
* addpost：给任一份作者数据并入 lnpost 与 q100
cap program drop addpost
program define addpost
    if $has==2 {
        qui merge 1:1 code qdate using "$posts", keep(1 3) nogen keepusing(post)
        gen double lnpost = ln(1+post)
    }
    if $has>=1 qui merge 1:1 code qdate using "$g100", keep(1 3) nogen
end
* run3：同一个回归跑三遍，a 照作者，b 加帖子总量的对数，c 只在同一季度、帖子数相近的公司之间比较
cap program drop run3
program define run3
    syntax, TAB(string) ITEM(string) Y(string) X(string) [ADD(string) IFF(string) WT(string)]
    local if ""
    if "`iff'"!="" local if "if `iff'"
    qui reghdfe `y' `x' `add' $c `if' `wt', $o
    put `tab' "`item' a" `y' `x'
    if $has==2 {
        qui reghdfe `y' `x' lnpost `add' $c `if' `wt', $o
        put `tab' "`item' b" `y' `x'
    }
    if $has>=1 {
        qui reghdfe `y' `x' `add' $c `if' `wt', $oq
        put `tab' "`item' c" `y' `x'
    }
end
* diff2：两组系数之差，全部变量与固定效应都按组交乘；a 照作者，c 同季度同组比较
cap program drop diff2
program define diff2
    syntax, TAB(string) ITEM(string) Y(string) X(string) G(string) [ADD(string) ADDC(string)]
    qui reghdfe `y' c.(`x' `add' $c)##i.`g', absorb(code#`g' qdate#`g') vce(cluster code)
    put `tab' "`item' a" `y' `x' 1.`g'#c.`x'
    if $has>=1 {
        qui reghdfe `y' c.(`x' `add' `addc' $c)##i.`g', absorb(code#`g' q100#`g') vce(cluster code)
        put `tab' "`item' c" `y' `x' 1.`g'#c.`x'
    }
end

*======================================================================
* 三、主模型（文章表2、图1、图2，正文第1节）
*======================================================================
use "$main", clear
qui destring drop_vol_tail_3pct major_shock major_shock_or_next, replace
addpost
gen byte use1 = AI_use>0
qui count
local n = r(N)
num 正文1.6 "公司季度总数" r(N)
qui count if AI_use==0
num 正文1.6 "自变量等于0的公司季度" r(N)
run3, tab(表2) item("AI使用活跃度") y(SYN) x(AI_use)
run3, tab(表2) item("有没有AI评论") y(SYN) x(use1)
if $has==2 {
    qui reghdfe SYN AI_use lnpost $c, $o
    put 表2 "帖子总量，与AI使用活跃度同放" SYN lnpost
    qui reghdfe SYN use1 lnpost $c, $o
    put 表2 "帖子总量，与有没有AI评论同放" SYN lnpost
    qui reghdfe SYN AI_use lnpost $c if use1, $o
    put 正文1.5 "只看有AI评论的公司季度 b" SYN AI_use
    * 帖子总量的作用在 12 个季度里是否相同
    qui reghdfe SYN AI_use i.qdate#c.lnpost $c, $o
    qui testparm i.qdate#c.lnpost, equal
    num 正文1.4 "帖子总量的系数12个季度相同的检验p值" r(p)
    * 控制上一季度的帖子总量
    xtset code qdate
    gen double Llnpost = L.lnpost
    qui reghdfe SYN AI_use Llnpost $c, $o
    put 正文1.5 "控制上一季度的帖子总量" SYN AI_use
    * 有 AI 评论的公司季度，由作者的数据倒推评论总数，核对帖子总量
    gen double lntot = ln((exp(ln_AI_use)-1)/AI_use*100)
    qui corr lntot lnpost
    num 正文1.4 "倒推的评论总数与帖子总量取对数后的相关系数" r(rho)
    * 图1：按帖子总量从少到多分 10 组，各组 AI 评论占比的平均值
    xtile d10 = lnpost, nq(10)
    forvalues k=1/10 {
        qui su AI_use if d10==`k'
        num 图1 "第`k'组" r(mean)
    }
}
* 图2：有 AI 评论的公司季度按占比从低到高分 10 组，以没有 AI 评论的公司季度为基准
xtile g10 = AI_use if use1, nq(10)
qui replace g10 = 0 if !use1
qui reghdfe SYN ib0.g10 $c, $o
forvalues k=1/10 {
    put 图2 "不控制帖子总量 第`k'组" SYN g10 `k'.g10
}
if $has==2 {
    qui reghdfe SYN ib0.g10 lnpost $c, $o
    forvalues k=1/10 {
        put 图2 "加入帖子总量 第`k'组" SYN g10 `k'.g10
    }
    foreach k in 1 10 {
        qui su post if g10==`k', d
        num 正文1.5 "占比第`k'组的帖子数中位数" r(p50)
    }
}

*======================================================================
* 四、内生性检验（文章表3、表4，正文第2节）
*======================================================================
run3, tab(表3) item("熵平衡") y(SYN) x(AI_use) iff(!missing(ebal_w_final)) wt([pweight=ebal_w_final])
if $has==2 {
    qui ivreghdfe SYN lnpost $c (AI_use=IV), absorb(code qdate) cluster(code)
    put 正文2 "工具变量第二阶段 b" SYN AI_use
}
cap confirm file "$industry"
if _rc==0 & "$industry"!="" {
    * $industry：code qdate ind，ind 是行业大类的代码，如 C39，没有的为空
    qui merge 1:1 code qdate using "$industry", keep(1 3) nogen
    gen str3 s1 = substr(ind,1,1)
    gen str3 sm = cond(s1=="C",ind,s1)
    egen ind2 = group(ind)                   // 两位代码的行业
    egen indm = group(sm)                    // 制造业按两位代码，其余按门类
    egen ind1 = group(s1)                    // 门类
    foreach v in ind2 indm ind1 {
        qui replace `v' = 0 if mi(`v')        // 没有行业代码的自成一组
    }
    gen str3 indf = ind                      // 没有行业代码的，用同一公司相邻季度补，只用来重算工具变量
    bys code (qdate): replace indf = indf[_n-1] if indf==""
    gen negq = -qdate
    bys code (negq): replace indf = indf[_n-1] if indf==""
    egen ind2f = group(indf)
    * 按附录的定义重算：同行业过去三期 AI 使用活跃度的平均值，样本开始之前按 0 计
    preserve
    qui drop if mi(ind2f)
    collapse (mean) m=AI_use, by(ind2f qdate)
    xtset ind2f qdate
    gen double past = (cond(mi(L1.m),0,L1.m)+cond(mi(L2.m),0,L2.m)+cond(mi(L3.m),0,L3.m))/3
    keep ind2f qdate past
    tempfile past
    qui save `past'
    restore
    qui merge m:1 ind2f qdate using `past', keep(1 3) nogen
    gen double flip = .29-past
    qui corr IV flip
    num 正文2 "公布的工具变量与0.29减去重算均值的相关系数" r(rho)
    qui levelsof qdate, local(qs)
    foreach q of local qs {
        local s : di %tq `q'
        foreach v in past flip IV {
            qui su `v' if qdate==`q'
            num 表4 "`s' `v'" r(mean)
        }
    }
    foreach g in code ind2 indm ind1 {
        qui ivreghdfe SYN $c (AI_use=IV), absorb(code qdate) cluster(`g')
        put 正文2 "工具变量第二阶段 按`g'聚类" SYN AI_use
        num 正文2 "按`g'聚类的KP F值" e(widstat)
    }
}
else di as txt "没有行业代码的数据，跳过工具变量的重算与按行业聚类"

*======================================================================
* 五、稳健性检验（文章表5）
*======================================================================
run3, tab(表5) item("控制百度搜索指数") y(SYN) x(AI_use) add(SVI) iff(alt_common_sample==1)
run3, tab(表5) item("控制高质量长评") y(SYN) x(AI_use) add(HQ_Non_AI) iff(alt_common_sample==1)
run3, tab(表5) item("两项都控制") y(SYN) x(AI_use) add(SVI HQ_Non_AI) iff(alt_common_sample==1)
run3, tab(表5) item("剔除重大事件季度") y(SYN) x(AI_use) iff(major_shock==0)
run3, tab(表5) item("再剔除后一季度") y(SYN) x(AI_use) iff(major_shock_or_next==0)
run3, tab(表5) item("剔除极端波动") y(SYN) x(AI_use) iff(drop_vol_tail_3pct==0)
run3, tab(表5) item("换成AI评论数对数") y(SYN) x(ln_AI_use)
run3, tab(表5) item("换成严格口径") y(SYN) x(AI_use_strict)
run3, tab(表5) item("换同步性算法") y(SYN1) x(AI_use)

*======================================================================
* 六、机制检验（文章表6），两组系数之差由交乘回归计算
*======================================================================
use "$group", clear
qui destring HighAna Highnews_50 LowRead HighDisp, replace
addpost
foreach g in HighAna Highnews_50 LowRead HighDisp {
    diff2, tab(表6) item("`g' 1减0") y(SYN) x(AI_use) g(`g')
}
use "$pub", clear
addpost
run3, tab(表6) item("与公开资讯的差异度") y(SYN) x(AI_use_X_NTPubDiff_top3) add(AI_use NTPubDiff_top3)
* 盈余公告：另外控制帖子总量与未预期盈余的交乘项
use "$pead", clear
qui destring LowRead Bad, replace
addpost
if $has==2 {
    gen double UEp = UE*lnpost
    gen double Zp  = abs_Z_UE*lnpost
    gen double Bp  = Bad*lnpost
    gen double BZp = Badabs_Z_UE*lnpost
}
foreach y in CAR_0_1 CAR_2_60 {
    qui reghdfe `y' $ue $c if sample_P6==1, $o
    put 表6 "盈余公告 a" `y' UEAI_use
    if $has==2 {
        qui reghdfe `y' $ue UEp $c if sample_P6==1, $oq
        put 表6 "盈余公告 c" `y' UEAI_use
    }
}
qui reghdfe CAR_2_60 $bad $c if sample_A9==1, $o
put 表6 "坏消息对好消息 a" CAR_2_60 Badabs_Z_UEAI_use
if $has==2 {
    qui reghdfe CAR_2_60 $bad Zp Bp BZp $c if sample_A9==1, $oq
    put 表6 "坏消息对好消息 c" CAR_2_60 Badabs_Z_UEAI_use
}
qui keep if complete_CAR_2_60==1 & !mi(LowRead)
qui reghdfe CAR_2_60 c.(UEAI_use UE AI_use AbTurn_q UEAbTurn_q $c)##i.LowRead, absorb(code#LowRead qdate#LowRead) vce(cluster code)
put 表6 "可读性低减高 a" CAR_2_60 UEAI_use 1.LowRead#c.UEAI_use
if $has==2 {
    qui reghdfe CAR_2_60 c.(UEAI_use UE AI_use AbTurn_q UEAbTurn_q UEp $c)##i.LowRead, absorb(code#LowRead q100#LowRead) vce(cluster code)
    put 表6 "可读性低减高 c" CAR_2_60 UEAI_use 1.LowRead#c.UEAI_use
}
use "$noise", clear
addpost
run3, tab(表6) item("噪音交易") y(Noise) x(AI_use)

*======================================================================
* 七、横截面检验（文章表7）
*======================================================================
use "$het", clear
qui destring HighAIAccess PostPolicy3Q, replace
addpost
foreach g in HighRetail HighAIAccess PostPolicy3Q {
    diff2, tab(表7) item("`g' 1减0") y(SYN) x(AI_use) g(`g')
}
postclose res

*======================================================================
* 八、与原文和附录印出的数字逐个比对（系数取四位小数、t 值取两位，另比观测数与调整后 R2）
*======================================================================
use "$out.dta", clear
keep if ustrpos(tab,"原文表")==1 | ustrpos(tab,"附表")==1
tempfile mine
qui save `mine'
clear
input str12 tab str4 item str26 iv double(pb pt) long pN double pr2
"原文表3" "1" "AI_use" -0.2006 -5.80 55814 0.4045
"原文表3" "2" "AI_use" -0.1878 -5.50 55814 0.4154
"原文表3" "2" "Size" 0.0747 1.45 55814 0.4154
"原文表3" "2" "Lev" 0.6185 4.55 55814 0.4154
"原文表3" "2" "ROA" -0.6503 -4.20 55814 0.4154
"原文表3" "2" "CFO" 0.6734 6.13 55814 0.4154
"原文表3" "2" "Fixed" 0.0660 0.52 55814 0.4154
"原文表3" "2" "Growth" -0.0332 -4.29 55814 0.4154
"原文表3" "2" "Listage" 0.3282 7.13 55814 0.4154
"原文表3" "2" "Share" -0.0148 -0.06 55814 0.4154
"原文表3" "2" "MB" -0.0631 -13.37 55814 0.4154
"原文表3" "2" "AbTurn" 0.9872 4.51 55814 0.4154
"原文表3" "2" "AI_Concept" 0.0292 0.50 55814 0.4154
"附表1" "1" "AI_use" -0.1801 -5.25 55814 0.4241
"附表2" "1" "IV" 0.3086 5.44 55793 .
"附表2" "2" "AI_use" -2.8658 -3.09 55793 .
"附表3" "1" "AI_use" -0.1846 -5.43 55794 0.4190
"附表3" "2" "AI_use" -0.1872 -5.49 55794 0.4154
"附表3" "3" "AI_use" -0.1844 -5.42 55794 0.4190
"附表4" "1" "AI_use" -0.1513 -3.85 35887 0.4248
"附表4" "2" "AI_use" -0.1282 -2.78 24646 0.4369
"附表4" "3" "AI_use" -0.1220 -3.47 52428 0.4298
"附表5" "1" "ln_AI_use" -0.2978 -34.61 55814 0.4331
"附表5" "2" "AI_use_strict" -0.2018 -4.58 55814 0.4153
"附表5" "3" "AI_use" -0.2256 -5.37 55814 0.4152
"原文表4" "1" "AI_use" -0.0149 -0.28 18618 0.4721
"原文表4" "2" "AI_use" -0.2544 -5.49 31570 0.3797
"原文表4" "3" "AI_use" -0.0090 -0.13 19522 0.4347
"原文表4" "4" "AI_use" -0.2549 -4.32 21024 0.4496
"原文表4" "5" "AI_use" -0.1016 -2.21 26286 0.4426
"原文表4" "6" "AI_use" -0.3133 -5.43 26373 0.3665
"原文表4" "7" "AI_use" -0.4315 -2.65 3462 0.5202
"原文表4" "8" "AI_use" 0.1103 1.17 8514 0.5167
"原文表5" "1" "AI_use" -0.1999 -5.85 55814 0.4156
"原文表5" "1" "NTPubDiff_top3" 0.8798 4.23 55814 0.4156
"原文表5" "1" "AI_use_X_NTPubDiff_top3" -1.9563 -2.39 55814 0.4156
"原文表6" "1" "UE" 0.0090 1.10 54202 0.0997
"原文表6" "1" "AI_use" 0.0029 1.61 54202 0.0997
"原文表6" "1" "UEAI_use" 0.1928 1.79 54202 0.0997
"原文表6" "1" "AbTurn_q" 0.0002 27.44 54202 0.0997
"原文表6" "1" "UEAbTurn_q" 0.0007 3.55 54202 0.0997
"原文表6" "2" "UE" 0.1073 3.68 54202 0.2225
"原文表6" "2" "AI_use" -0.0164 -3.00 54202 0.2225
"原文表6" "2" "UEAI_use" -0.6942 -2.02 54202 0.2225
"原文表6" "2" "AbTurn_q" -0.0001 -8.83 54202 0.2225
"原文表6" "2" "UEAbTurn_q" 0.0005 1.04 54202 0.2225
"附表9" "1" "Badabs_Z_UEAI_use" 0.0350 2.10 54195 0.2224
"附表9" "2" "Badabs_Z_UEAI_use" 0.0383 2.38 54195 0.2209
"附表10" "1" "UEAI_use" -1.2391 -2.86 25758 0.2239
"附表10" "2" "UEAI_use" 0.1867 0.34 25746 0.1913
"附表11" "1" "AI_use" -0.0108 -4.50 55794 0.7034
"附表11" "2" "Noise" 0.2419 3.13 55794 0.4151
"附表11" "3" "AI_use" -0.1849 -5.41 55794 0.4155
"附表11" "3" "Noise" 0.2318 3.00 55794 0.4155
"原文表7" "1" "AI_use" -0.2538 -4.29 28174 0.3763
"原文表7" "2" "AI_use" -0.1120 -2.71 26959 0.4857
"原文表7" "3" "AI_use" -0.0961 -1.72 13415 0.4147
"原文表7" "4" "AI_use" -0.2799 -5.96 41355 0.4224
"原文表7" "5" "AI_use" -0.1726 -2.55 13195 0.4413
"原文表7" "6" "AI_use" -0.3549 -3.89 14084 0.4638
end
merge 1:1 tab item iv using `mine', keep(1 3)
gen byte ok = _merge==3 & abs(real(string(b,"%12.4f"))-pb)<1e-6 & abs(real(string(t,"%12.2f"))-pt)<1e-6 & N==pN & (mi(pr2) | abs(real(string(r2a,"%12.4f"))-pr2)<1e-6)
qui count
di as txt "比对的系数 " r(N) " 个"
qui count if !ok
di as txt "四舍五入后有任何一项不同的 " r(N) " 个"
list tab item iv pb b pt t pN N pr2 r2a if !ok, noobs
use "$out.dta", clear
export delimited using "$out.csv", replace
