import sys; sys.path.insert(0,'python')
import pandas as pd, numpy as np, pyreadr, pyfixest as pf, warnings; warnings.filterwarnings('ignore')
import base
P="dados/processados/"
RACAS=["Branca","Preta","Parda","Indígena","Amarela"]
painel=base.painel; mun=sorted(painel.code_muni.unique())
nas=pyreadr.read_r(P+"nascidos_mun_mes.rds")[None]
nas=nas[~nas.code_muni.str.endswith('0000') & nas.code_muni.isin(mun) & (nas.ano>=2011)].copy()
nr=pyreadr.read_r(P+"nascidos_mun_mes_raca.rds")[None]
conh=nr[nr.raca.isin(RACAS)].groupby(['code_muni','ano','raca'],as_index=False).nv.sum()
tot=conh.groupby(['code_muni','ano']).nv.transform('sum'); conh['p']=conh.nv/tot; pm=conh[tot>=20][['code_muni','ano','raca','p']]
conh['uf']=conh.code_muni.str[:2]; pu=conh.groupby(['uf','ano','raca'],as_index=False).nv.sum(); pu['p_uf']=pu.nv/pu.groupby(['uf','ano']).nv.transform('sum')
anos_r=sorted(nr.ano.unique())
nas['ano_r']=nas.ano.map(lambda x: min(anos_r,key=lambda a:abs(a-x)))
nas['uf']=nas.code_muni.str[:2]
b=nas.merge(pd.DataFrame({'raca':RACAS}),how='cross')
b=b.merge(pm.rename(columns={'ano':'ano_r'}),on=['code_muni','ano_r','raca'],how='left').merge(pu[['uf','ano','raca','p_uf']].rename(columns={'ano':'ano_r'}),on=['uf','ano_r','raca'],how='left')
usa_uf=b.groupby(['code_muni','ano','mes']).p.transform(lambda s: s.isna().all())
b['pp']=np.where(usa_uf,b.p_uf.fillna(0),b.p.fillna(0)); b['nvr']=b.nv*b.pp
# survival
ob=pyreadr.read_r(P+"obitos_uf_ano.rds")[None]
raz=nas.groupby(['uf','ano'],as_index=False).nv.sum().merge(ob,on=['uf','ano'],how='left')
raz['q_neo']=raz.d_neo/raz.nv; raz['q_pn']=raz.d_pn/raz.nv; raz['q_14']=raz.d_14.fillna(0)/raz.nv
months=pd.date_range('2011-01-01','2025-12-01',freq='MS'); T=len(months)
mi={m:i for i,m in enumerate(mun)}; ri={r:i for i,r in enumerate(RACAS)}
NV=np.zeros((len(mun),5,T))
b['t']=(b.ano-2011)*12+b.mes-1
np.add.at(NV,(b.code_muni.map(mi).values,b.raca.map(ri).values,b.t.values.astype(int)),b.nvr.values)
Q=np.zeros((len(mun),3,T)); uf_of=np.array([m[:2] for m in mun])
rz=raz.set_index(['uf','ano'])
for j,(u) in enumerate(sorted(set(uf_of))):
    idx=np.where(uf_of==u)[0]
    for y in range(2011,2026):
        q=rz.loc[(u,y)] if (u,y) in rz.index else None
        if q is None: continue
        Q[np.ix_(idx,[0],range((y-2011)*12,(y-2010)*12))]=q.q_neo; Q[np.ix_(idx,[1],range((y-2011)*12,(y-2010)*12))]=q.q_pn; Q[np.ix_(idx,[2],range((y-2011)*12,(y-2010)*12))]=q.q_14
L6=np.zeros((len(mun),5,T)); L59=np.zeros((len(mun),5,T))
for a in range(60):
    f_neo=0.5 if a==0 else 1; f_pn=0 if a==0 else ((a-0.5)/11 if a<=11 else 1); f_14=0 if a<=11 else (a-11.5)/48
    s=NV*(1-f_neo*Q[:,[0],:]-f_pn*Q[:,[1],:]-f_14*Q[:,[2],:])
    sh=np.zeros_like(s); 
    if a==0: sh=s
    else: sh[:,:,a:]=s[:,:,:-a]
    if a<=5: L6+=sh
    else: L59+=sh
yr=months.year.values; alvo=(months>=pd.Timestamp('2024-07-01'))
rows=[]
for gname,arr in (('lt_6m',L6),('6m_4a',L59)):
    for per in [2016,2017,2018,2019,9999]:
        mask=alvo if per==9999 else (yr==per)
        pa=np.clip(arr[:,:,mask],0,None).sum(2)/12
        for r in range(5):
            rows.append(pd.DataFrame({'code_muni':mun,'raca':RACAS[r],'ano':per,'grupo':gname,'pa':pa[:,r]}))
pop=pd.concat(rows); pop.to_pickle('dados/python/pop_raca.pkl'); print(pop.groupby(['grupo','ano']).pa.sum())
