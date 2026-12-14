import sys; sys.path.insert(0,'python')
import pandas as pd, numpy as np, base
p=base.painel
c={2010:{'Brasil':[2713244,2694909+2726957+2790782+2870266],'Norte':[302465,303772+310340+316156+320815],'Nordeste':[819180,828197+845247+860196+879089],'Sudeste':[1026440,1011812+1021495+1047180+1077367],'Sul':[354173,341968+341746+354475+371382],'Centro-Oeste':[210986,209160+208129+212775+221613]},
   2022:{'Brasil':[2358265,2353945+2563419+2699784+2729447],'Norte':[269953,267503+286033+296721+292813],'Nordeste':[676571,678826+731668+771790+776557],'Sudeste':[870682,872140+964015+1019303+1044788],'Sul':[331990,330884+358266+376336+378854],'Centro-Oeste':[209069,204592+223437+235634+236435]}}
rows=[]
for y in (2010,2022):
    d=p[p.data==pd.Timestamp(f'{y}-08-01')].copy()
    d['g']=np.where(d.faixa=='1_4a','1–4 years','< 1 year')
    est=d.groupby(['regiao','g'])['pop'].sum()
    for reg in ['Brasil','Norte','Nordeste','Sudeste','Sul','Centro-Oeste']:
        for i,g in enumerate(['< 1 year','1–4 years']):
            e=est.xs(g,level='g').sum() if reg=='Brasil' else est[(reg,g)]
            cc=c[y][reg][i]; rows.append((y,reg,g,round(e),cc,round(100*(e/cc-1),1)))
r=pd.DataFrame(rows,columns=['ano','regiao','idade','estudo','censo','dif%']); print(r.to_string()); r.to_csv('saidas/python/validacao.csv',index=False)
# municipal-level agreement 2022 not available (census by municipality not fetched)
