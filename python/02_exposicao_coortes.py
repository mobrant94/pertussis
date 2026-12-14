import pandas as pd, numpy as np
from collections import Counter
# person-time weights by birth year for ages a1..a2 months during Jul 2024-Dec 2025
def pesos(a1,a2):
    c=Counter()
    for y in (2024,2025):
        for m in range(1,13):
            if y==2024 and m<7: continue
            t=y*12+m-1
            for age in range(a1,a2+1): c[(t-age)//12]+=1
    tot=sum(c.values()); return {k:v/tot for k,v in c.items()}
W_DTP=pesos(6,59); W_TDAP=pesos(0,5)
print(W_DTP); print(W_TDAP)
ca=pd.read_pickle('dados/python/cobertura_mun_ano.pkl')
def expo(col, W, impute2024=False, excl120=False):
    d=ca[['code_muni','ano',col,col+'_bruta','nv']].copy()
    if excl120: d.loc[d[col+'_bruta']>120,col]=np.nan
    rows=[]
    piv=d.pivot(index='code_muni',columns='ano',values=col)
    nv=d.pivot(index='code_muni',columns='ano',values='nv')
    gap=pd.Series(0.0,index=piv.index); wsum=pd.Series(0.0,index=piv.index); cov=gap.copy()
    for y,w in W.items():
        yy=min(y,2024)
        if impute2024 and yy==2024: yy=2023
        n=nv[min(y,2024)] if min(y,2024) in nv else nv[2024]
        ww=w*n/12  # births-weighted person-time (nv per birth-month)
        c=piv[yy]
        ok=c.notna()&ww.notna()&(ww>0)
        cov=cov.add((ww*c).where(ok,0),fill_value=0); wsum=wsum.add(ww.where(ok,0),fill_value=0)
    totw=sum(W[y]*nv[min(y,2024)]/12 for y in W)
    val=cov/wsum
    val[wsum/totw<0.5]=np.nan
    return val
out=pd.DataFrame({
 'gap_coorte':100-expo('dtp',W_DTP),
 'gap_coorte_imp':100-expo('dtp',W_DTP,impute2024=True),
 'gap_coorte_120':100-expo('dtp',W_DTP,excl120=True),
 'dtp_coorte':expo('dtp',W_DTP),
 'dtpa_coorte':expo('dtpa',W_TDAP),
 'dtpa_coorte_imp':expo('dtpa',W_TDAP,impute2024=True),
 'dtpa_coorte_120':expo('dtpa',W_TDAP,excl120=True),
}).reset_index()
old=pd.read_pickle('dados/python/cobertura_mun.pkl')
out=out.merge(old,on='code_muni',how='left')
out['delta_coorte']=out.dtp_coorte-out.dtp_pre
# pre gap 2010-14 for scenario
out['gap_pre']=100-out.dtp_pre
out.to_pickle('dados/python/expo_coorte.pkl')
print(out[['gap_coorte','nao_vac','gap_coorte_imp','gap_coorte_120','dtpa_coorte','dtpa_2324','delta_coorte','delta_dtp']].describe().T.round(2))
print(out[['gap_coorte','nao_vac','dtpa_coorte','dtpa_2324','delta_coorte','delta_dtp']].corr().round(3))
