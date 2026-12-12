"""第四篇（李海彤等，《会计研究》2026年第9期）：个体安慰剂检验换一种随机办法。

作者把自变量在所有观测之间逐行打乱。试点是按城市选的，这里改成在城市之间随机分配试点：
每个城市连同它的首次试点年份一起重新分配，重新估计主模型，看真实系数在随机得到的系数里特不特别。

用法：python placebo_by_city.py <作者数据.dta> <城市分组.dta：id year city> <输出的 csv 文件>
"""
import sys
import numpy as np, pandas as pd
d=pd.read_stata(sys.argv[1],convert_categoricals=False).merge(pd.read_stata(sys.argv[2]),on=["id","year"],how="left")
CONTROL="lnsize age growth roa TobinQ leverage inshold top1 board indep webper".split()
i=d.id.astype("category").cat.codes.values; t=d.year.astype(int).values-1; ni,nt=i.max()+1,13; ci=np.bincount(i,minlength=ni).astype(float); ct=np.bincount(t,minlength=nt).astype(float); year=t+1
def within(x):
    """减去企业均值与年份均值，反复到收敛，等于放进企业与年份固定效应"""
    x=x.astype(float).copy()
    for _ in range(500):
        a=np.bincount(i,x,ni)/ci; x-=a[i]; b=np.bincount(t,x,nt)/ct; x-=b[t]
        if np.abs(b).max()<1e-9: break
    return x
Q,_=np.linalg.qr(np.column_stack([within(d[c].values) for c in CONTROL]))
def with_control(x): w=within(x); return w-Q@(Q.T@w)
def beta(clean):
    y=clean(d.cash.values)
    def f(x): r=clean(x); return (r@y)/(r@r)
    return f
group=lambda s:s.astype("category").cat.codes.values
first=np.where(d.tp.values==1,year,99)                                                  # 99 表示从未试点
start=lambda g:pd.Series(first).groupby(g).min().values                                 # 每个城市的首次试点年份
city=group(d.city); unit=group(d.city.astype(str)+"|"+d.TREAT.astype(int).astype(str))  # unit：同一城市的试点公司与非试点公司分开
def report(name,s,b0): print(name,"| 次数",len(s),"| 随机系数的标准差",round(s.std(),5),"| 绝对值不小于真实系数的次数",int((np.abs(s)>=abs(b0)).sum()),"| 占比",round(float((np.abs(s)>=abs(b0)).mean()),4),flush=True)

f=beta(with_control); b0=f(d.tp.values); print("主模型系数",round(b0,6))
rng=np.random.default_rng(123); R=1000; eu,ec=start(unit),start(city)
s_unit=np.array([f((year>=rng.permutation(eu)[unit]).astype(float)) for _ in range(R)])
s_row =np.array([f(rng.permutation(d.tp.values)) for _ in range(R)])
s_city=np.array([f((year>=rng.permutation(ec)[city]).astype(float)) for _ in range(R)])
report("加控制变量，按作者的办法逐行打乱",s_row,b0); report("加控制变量，在城市之间随机分配",s_city,b0); report("加控制变量，同城试点与非试点公司分开再分配",s_unit,b0)
pd.DataFrame({"row":s_row,"city":s_city,"unit":s_unit}).to_csv(sys.argv[3],index=False)
for name,clean in (("不加控制变量",within),("加控制变量",with_control)):
    f=beta(clean); b0=f(d.tp.values); rng=np.random.default_rng(2026); report(name+"，在城市之间随机分配",np.array([f((year>=rng.permutation(ec)[city]).astype(float)) for _ in range(4000)]),b0)
