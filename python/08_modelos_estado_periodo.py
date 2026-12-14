import sys; sys.path.insert(0,'python')
import pandas as pd, numpy as np, warnings; warnings.filterwarnings('ignore')
import base
e=pd.read_pickle('dados/python/expo_coorte.pkl'); base.cob=e
base.EXP={'gap':('6m_4a','gap_coorte',1),'delta':('6m_4a','delta_coorte',-1),'dtpa':('lt_6m','dtpa_coorte',-1),'dtpa_old':('lt_6m','dtpa_2324',-1),'gap_old':('6m_4a','nao_vac',1)}
for k in base.EXP:
    d=base.prep('principal',k)
    m=base.fit(d,fe='code_muni + uf^ano'); 
    nm=d.groupby('code_muni').casos.sum(); 
    print(k,'UFxperiodo',base.rr(m),'mun com caso',(nm>0).sum())
