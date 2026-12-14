import sys; sys.path.insert(0,'python')
import pandas as pd, numpy as np, pyreadr, pyfixest as pf, warnings; warnings.filterwarnings('ignore')
import base
e=pd.read_pickle('dados/python/expo_coorte.pkl')
a=pyreadr.read_r('dados/processados/aps_mun.rds')[None][['code_muni','aps']]
base.cob=e.merge(a,on='code_muni',how='left')
base.EXP={'gap':('6m_4a','gap_coorte',1),'gap_old':('6m_4a','nao_vac',1),'delta':('6m_4a','delta_coorte',-1),'delta_old':('6m_4a','delta_dtp',-1),'dtpa':('lt_6m','dtpa_coorte',-1),'dtpa_old':('lt_6m','dtpa_2324',-1)}
for k in base.EXP:
  for cen in ('raw','c'):
    d=base.prep('principal',k); d=d[d.aps.notna()].copy()
    f=d.aps/10 if cen=='raw' else (d.aps-d.aps.mean())/10
    d['fa']=f*d.alvo; d['cfa']=d.contalvo*f
    d['lpa']=np.log(d.pa); d['ano']=d.ano.astype(int).astype(str)
    m=pf.fepois('casos ~ contalvo + fa + cfa | code_muni + regiao^ano',data=d,offset='lpa',vcov={'CRV1':'code_muni'})
    b=m.coef()['cfa']; s=m.se()['cfa']
    print(k,cen,'ratio per10',np.round(np.exp([b,b-1.96*s,b+1.96*s]),3),'over50',np.round(np.exp(5*np.array([b,b-1.96*s,b+1.96*s])),2))
