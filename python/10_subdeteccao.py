import sys; sys.path.insert(0,'python')
import pandas as pd, numpy as np, warnings; warnings.filterwarnings('ignore')
import base
e=pd.read_pickle('dados/python/expo_coorte.pkl'); base.cob=e
base.EXP={'gap':('6m_4a','gap_coorte',1),'gap_old':('6m_4a','nao_vac',1)}
print(pd.Series(base.painel.regiao.unique()))
for k in base.EXP:
  d=base.prep('principal',k)
  f=np.where((d.alvo==1)&(d.regiao=='Norte'),2.2,np.where((d.alvo==1)&(d.regiao=='Nordeste'),2.8,1.0))
  d['casos2']=d.casos*f
  for fe in ('code_muni + ano','code_muni + regiao^ano'):
    m=base.fit(d,fe=fe,y='casos2'); print(k,fe,base.rr(m))
