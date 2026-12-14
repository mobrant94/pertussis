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
# 1. period comparison H2 2024 vs 2025 (bienio window: Jan2024-Dec2025, split)
p=base.painel.copy(); p=p[p.ano.between(2016,2019)|(p.data>='2024-07-01')].copy()
p['per']=np.where(p.data>='2025-01-01','p25',np.where(p.data>='2024-07-01','p24','ref'))
p['ano2']=np.where(p.per=='ref',p.ano.astype(int).astype(str),p.per)
p['grupo']=np.where(p.faixa=='lt_6m','lt_6m','6m_4a')
g=p.groupby(['code_muni','regiao','uf','grupo','ano2','per'],as_index=False).agg(casos=('casos','sum'),pop=('pop','sum'))
g['pa']=g['pop']/12; g=g[g.pa>0].merge(e,on='code_muni').merge(a,on='code_muni',how='left'); g['lpa']=np.log(g.pa)
for k,(grp,col,s) in base.EXP.items():
    d=g[(g.grupo==grp)&g[col].notna()].copy(); x=s*d[col]/10
    d['c24']=x*(d.per=='p24'); d['c25']=x*(d.per=='p25')
    m=pf.fepois('casos ~ c24 + c25 | code_muni + regiao^ano2',data=d,offset='lpa',vcov={'CRV1':'code_muni'})
    print(k,'H2-24',np.exp(m.coef()['c24']).round(3),'2025',np.exp(m.coef()['c25']).round(3),'ratio,p',wald(m,'c24','c25'))
# FHS <50 vs >=80, 6m-4y
d=g[(g.grupo=='6m_4a')&g.cat_aps.notna()].copy()
for c,nm in (('< 50%','a1'),('50–79,9%','a2')):
    d[nm+'24']=((d.cat_aps==c)&(d.per=='p24')).astype(int); d[nm+'25']=((d.cat_aps==c)&(d.per=='p25')).astype(int)
m=pf.fepois('casos ~ a124 + a125 + a224 + a225 | code_muni + regiao^ano2',data=d,offset='lpa',vcov={'CRV1':'code_muni'})
print('FHS<50 H2-24',np.exp(m.coef()['a124']).round(2),'2025',np.exp(m.coef()['a125']).round(2),'ratio,p',wald(m,'a124','a125'))
# 2. regional slopes
REG=['Norte','Nordeste','Sudeste','Sul','Centro-Oeste']
for k in base.EXP:
    d=base.prep('principal',k); 
    for r in REG: d['r_'+r[:3]]=d.contalvo*(d.regiao==r)
    terms=' + '.join('r_'+r[:3] for r in REG)
    dd=d.copy(); dd['lpa']=np.log(dd.pa); dd['ano']=dd.ano.astype(int).astype(str)
    m=pf.fepois(f'casos ~ {terms} | code_muni + regiao^ano',data=dd,offset='lpa',vcov={'CRV1':'code_muni'})
    out=[]
    for r in REG:
        t='r_'+r[:3]; b,se=m.coef()[t],m.se()[t]; out.append(f'{r} {np.exp(b):.2f} ({np.exp(b-1.96*se):.2f}–{np.exp(b+1.96*se):.2f})')
    b=m.coef().values; V=m._vcov; R=np.array([[1,-1,0,0,0],[1,0,-1,0,0],[1,0,0,-1,0],[1,0,0,0,-1]]); rb=R@b
    chi=float(rb@np.linalg.inv(R@V@R.T)@rb); print(k,'; '.join(out),'p het',round(stats.chi2.sf(chi,4),3))
# 3. hospitalized cases outcome
c=pd.read_parquet('saidas/sinan_ind/casos_confirmados_lt5.parquet')
c=c[c.periodo.isin(['2016–2019','jul/2024–dez/2025'])&(c.cs_hospita==1)].copy()
c['ano']=np.where(c.periodo=='jul/2024–dez/2025',9999,pd.to_datetime(c.dt_sin).dt.year); c['grupo']=np.where(c.idade_meses<6,'lt_6m','6m_4a')
h=c.groupby(['code_muni','ano','grupo']).size().rename('hosp').reset_index()
for k in base.EXP:
    d=base.prep('principal',k); d=d.merge(h,on=['code_muni','ano','grupo'],how='left'); d['hosp']=d.hosp.fillna(0)
    m=base.fit(d,y='hosp'); print(k,'hosp',base.rr(m),'n hosp onda',d.hosp[d.alvo==1].sum())
