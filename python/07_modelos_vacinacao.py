import sys; sys.path.insert(0,'python')
import pandas as pd, numpy as np, pyfixest as pf, warnings; warnings.filterwarnings('ignore')
import base
e=pd.read_pickle('dados/python/expo_coorte.pkl')
cols=['gap_coorte','gap_coorte_imp','gap_coorte_120','delta_coorte','dtpa_coorte','dtpa_coorte_120','nao_vac','delta_dtp','dtpa_2324']
base.cob=e[['code_muni']+cols+['dtp_pre']]
EXP={'gap':('6m_4a','gap_coorte',1),'gap_imp':('6m_4a','gap_coorte_imp',1),'gap_120':('6m_4a','gap_coorte_120',1),'gap_old':('6m_4a','nao_vac',1),
     'delta':('6m_4a','delta_coorte',-1),'delta_old':('6m_4a','delta_dtp',-1),
     'dtpa':('lt_6m','dtpa_coorte',-1),'dtpa_120':('lt_6m','dtpa_coorte_120',-1),'dtpa_old':('lt_6m','dtpa_2324',-1)}
base.EXP=EXP
res=[]
for j in ['principal','bienio','jul_dez_2024','ano_2024','ano_2025']:
  for e_ in EXP:
    if j!='principal' and e_ not in ('gap','delta','dtpa'): continue
    for spec,fe in [('regiao','code_muni + regiao^ano'),('nacional','code_muni + ano')]:
      if j!='principal' and spec=='nacional': continue
      d=base.prep(j,e_)
      m=base.fit(d,fe=fe); r=base.rr(m)
      nm=d[d.alvo==1].code_muni.nunique()
      res.append((j,e_,spec,*r,d.loc[d.alvo==1,'casos'].sum(),nm))
    if j=='principal' and e_ in('gap','delta','dtpa'):
      d=base.prep(j,e_,casos_col='casos_lab'); m=base.fit(d); res.append((j,e_,'lab',*base.rr(m),d.loc[d.alvo==1,'casos'].sum(),0))
r=pd.DataFrame(res,columns=['jan','exp','spec','rr','lo','hi','casos','nmun']); print(r.to_string()); r.to_csv('saidas/python/modelos_coorte.csv',index=False)
