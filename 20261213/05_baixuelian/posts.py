"""第五篇（白雪莲等，《会计研究》2026年第9期）：把股吧帖子的日度统计加总到公司季度。

输入：CNRDS“上市公司股吧帖子统计（自然日）”导出的 xlsx，按年份放在子文件夹里（2022、2023、2024、2025）。
用到的列：Scode（股票代码）、Date（统计日期）、Tpostnum（帖子总量）、Commentnum（评论数）。
输出：code（股票代码，数值）、qdate（季度）、post（帖子总量）、comment（评论数）、days（有记录的天数）。

用法：python posts.py <xlsx 所在文件夹> <输出的 dta 文件>
"""
import collections,re,sys,xml.etree.ElementTree as E,zipfile
from multiprocessing import Pool
from pathlib import Path
import pandas as pd
NS="{http://schemas.openxmlformats.org/spreadsheetml/2006/main}"

def day(v):
    """日期可能是文本，也可能是 Excel 的天数"""
    v=str(v)
    return pd.Timestamp("1899-12-30")+pd.Timedelta(days=int(float(v))) if re.match(r"^\d{5}(\.0)?$",v) else pd.Timestamp(v[:10])

def one(path):
    """逐行读一个 xlsx（文件很大，不整个载入），加总到公司季度"""
    z=zipfile.ZipFile(path); shared=[]
    if "xl/sharedStrings.xml" in z.namelist():
        for _,el in E.iterparse(z.open("xl/sharedStrings.xml")):
            if el.tag==NS+"si": shared.append("".join(t.text or "" for t in el.iter(NS+"t"))); el.clear()
    sheet=next(n for n in z.namelist() if n.startswith("xl/worksheets/sheet")); head=None; total=collections.defaultdict(lambda:[0.0,0.0,0]); rows=0
    for _,el in E.iterparse(z.open(sheet)):
        if el.tag!=NS+"row": continue
        row={}
        for c in el.iter(NS+"c"):
            x=c.find(NS+"v"); v=x.text if x is not None else "".join(t.text or "" for t in c.iter(NS+"t"))
            row[re.match(r"[A-Z]+",c.get("r")).group(0)]=shared[int(v)] if c.get("t")=="s" and v is not None else v
        el.clear()
        if head is None: head={name:col for col,name in row.items()}; continue
        code=str(row.get(head["Scode"]) or "")
        if not code[:1].isdigit(): continue                      # 第二行是中文列名
        t=day(row[head["Date"]]); a=total[int(code),t.year,t.quarter]; rows+=1
        for i,name in enumerate(("Tpostnum","Commentnum")):
            try: a[i]+=float(row.get(head[name]) or 0)
            except ValueError: pass
        a[2]+=1
    return Path(path).name,rows,[(*k,*v) for k,v in total.items()]

if __name__=="__main__":
    src,out=Path(sys.argv[1]),sys.argv[2]; files=sorted(str(f) for y in (2022,2023,2024,2025) for f in (src/str(y)).glob("*.xlsx")); parts=[]
    with Pool(8) as p:
        for name,rows,part in p.imap(one,files): print(name,rows,flush=True); parts+=part
    d=pd.DataFrame(parts,columns=["code","year","quarter","post","comment","days"]).groupby(["code","year","quarter"],as_index=False).sum()
    d["qdate"]=pd.PeriodIndex.from_fields(year=d.year,quarter=d.quarter,freq="Q").to_timestamp(); d[["code","qdate","post","comment","days"]].to_stata(out,write_index=False,convert_dates={"qdate":"tq"}); print("公司季度",len(d))
