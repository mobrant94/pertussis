import sys; sys.path.insert(0,'python')
import pandas as pd, numpy as np, pyfixest as pf, pyreadr, warnings; warnings.filterwarnings('ignore')
from scipy import stats
import base
e=pd.read_pickle('dados/python/expo_coorte.pkl'); base.cob=e
base.EXP={'gap':('6m_4a','gap_coorte',1),'dtpa':('lt_6m','dtpa_coorte',-1)}
print('NA gap',e.gap_coorte.isna().sum(),'NA dtpa',e.dtpa_coorte.isna().sum())
a=pyreadr.read_r(base.P+'aps_mun.rds')[None][['code_muni','aps','cat_aps']]
def wald(m,t1,t2):
    b=m.coef(); V=pd.DataFrame(m._vcov,index=b.index,columns=b.index); d=b[t1]-b[t2]; se=np.sqrt(V.loc[t1,t1]+V.loc[t2,t2]-2*V.loc[t1,t2])
    return np.exp(d), 2*stats.norm.sf(abs(d/se))
# 2. regional slopes
REG=['Norte','Nordeste','Sudeste','Sul','Centro-Oeste']
for k in base.EXP:
    d=base.prep('principal',k); 
    for r in REG: d['r_'+r.replace('-','')]=d.contalvo*(d.regiao==r)
    terms=' + '.join('r_'+r.replace('-','') for r in REG)
    dd=d.copy(); dd['lpa']=np.log(dd.pa); dd['ano']=dd.ano.astype(int).astype(str)
    m=pf.fepois(f'casos ~ {terms} | code_muni + regiao^ano',data=dd,offset='lpa',vcov={'CRV1':'code_muni'})
    out=[]; print(list(m.coef().index))
    for r in [r for r in REG if 'r_'+r.replace('-','') in m.coef().index]:
        t='r_'+r.replace('-',''); b,se=m.coef()[t],m.se()[t]; out.append(f'{r} {np.exp(b):.2f} ({np.exp(b-1.96*se):.2f}–{np.exp(b+1.96*se):.2f})')
    b=m.coef().values; V=m._vcov; n=len(b); R=np.hstack([np.ones((n-1,1)),-np.eye(n-1)]); rb=R@b
    chi=float(rb@np.linalg.inv(R@V@R.T)@rb); print(k,'; '.join(out),'p het',round(stats.chi2.sf(chi,4),3))
# 3. hospitalized cases outcome
c=pd.read_parquet('saidas/sinan_ind/casos_confirmados_lt5.parquet')
c=c[c.periodo.isin(['2016–2019','jul/2024–dez/2025'])&(c.cs_hospita==1)].copy()
c['ano']=np.where(c.periodo=='jul/2024–dez/2025',9999,pd.to_datetime(c.dt_sin).dt.year); c['grupo']=np.where(c.idade_meses<6,'lt_6m','6m_4a')
h=c.groupby(['code_muni','ano','grupo']).size().rename('hosp').reset_index()
for k in base.EXP:
    d=base.prep('principal',k); d=d.merge(h,on=['code_muni','ano','grupo'],how='left'); d['hosp']=d.hosp.fillna(0)
    m=base.fit(d,y='hosp'); print(k,'hosp',base.rr(m),'n hosp onda',d.hosp[d.alvo==1].sum())
