import sys; sys.path.insert(0,'python')
import pandas as pd, numpy as np, pyfixest as pf, pyreadr, pickle, warnings; warnings.filterwarnings('ignore')
from scipy import stats
import base
e=pd.read_pickle('dados/python/expo_coorte.pkl'); base.cob=e
base.EXP={'gap':('6m_4a','gap_coorte',1),'delta':('6m_4a','delta_coorte',-1),'dtpa':('lt_6m','dtpa_coorte',-1)}
a=pyreadr.read_r(base.P+'aps_mun.rds')[None][['code_muni','aps','cat_aps']]
ca=pd.read_pickle('dados/python/cobertura_mun_ano.pkl')
OUT={}
# ---- tertiles
nv=ca[ca.ano.between(2019,2024)].groupby('code_muni').nv.sum(); nv24=ca[ca.ano==2024].set_index('code_muni').nv
E=e.set_index('code_muni')
def ter(x,w):
    k=x.notna()&w.notna()&(w>0); o=x[k].sort_values(); cw=w[k][o.index].cumsum()/w[k].sum()
    c1=o[cw>=1/3].iloc[0]; c2=o[cw>=2/3].iloc[0]
    return pd.cut(x,[-np.inf,c1,c2,np.inf],labels=[1,2,3]),round(c1,1),round(c2,1)
tg,g1,g2=ter(E.gap_coorte,nv.reindex(E.index)); tt,t1,t2=ter(E.dtpa_coorte,nv24.reindex(E.index))
dc=pd.cut(E.delta_coorte,[-np.inf,-10,0,np.inf],right=False,labels=['Decline ≥ 10 pp','Decline < 10 pp','Stable or increase'])
cats=pd.DataFrame({'tg':tg,'tt':tt,'dc':dc}).reset_index()
OUT['cuts']=dict(gap=(g1,g2,tg.value_counts().sort_index().tolist()),dtpa=(t1,t2,tt.value_counts().sort_index().tolist()),delta=dc.value_counts().to_dict())
print(OUT['cuts'])
# ---- F4 preventable
def prevent(k, dfun):
    d=base.prep('principal',k); m=base.fit(d); b=m.coef()['contalvo']; se=m.se()['contalvo']
    obs=d[d.alvo==1].groupby('code_muni').casos.sum(); mun=E.loc[obs.index]; D=(dfun(mun)/10).clip(lower=0)
    r=[(obs*(1-np.exp(-bb*D))).sum() for bb in (b,b-1.96*se,b+1.96*se)]
    return r+[int(obs.sum())]
OUT['f4']={'gap':prevent('gap',lambda m: m.gap_coorte-(100-m.dtp_pre.clip(upper=100))),'dtpa':prevent('dtpa',lambda m: 80-m.dtpa_coorte)}
print('f4',OUT['f4'])
# ---- F4S QBA
p=base.recorte('principal'); 
ref=p[p.alvo==0].groupby('regiao')[['notif','pop']].sum(); on=p[p.alvo==1].groupby('regiao')[['notif','pop']].sum()
var=(on.notif/on['pop'])/(ref.notif/ref['pop'])
sse=((on.loc[['Sul','Sudeste']].notif.sum()/on.loc[['Sul','Sudeste']]['pop'].sum())/(ref.loc[['Sul','Sudeste']].notif.sum()/ref.loc[['Sul','Sudeste']]['pop'].sum()))
fac={'No correction':{'Norte':1,'Nordeste':1},'Fixed factor 1.5×':{'Norte':1.5,'Nordeste':1.5},'Fixed factor 2.0×':{'Norte':2,'Nordeste':2},
 'Notification at 2016–2019 level':{r:max(1,1/var[r]) for r in ['Norte','Nordeste']},'Fixed factor 3.0×':{'Norte':3,'Nordeste':3},
 'Same change as South and Southeast':{r:max(1,sse/var[r]) for r in ['Norte','Nordeste']}}
print('factors',fac)
pm=base.painel; rt=pm[pm.ano.between(2016,2019)].groupby(['faixa','regiao','mes'],observed=True).apply(lambda g: g.casos.sum()/g['pop'].sum()).rename('tx').reset_index()
oe=p[p.alvo==1].merge(rt,on=['faixa','regiao','mes']); oe['esp']=oe.tx*oe['pop']
oeR=oe.groupby('regiao').agg(obs=('casos','sum'),esp=('esp','sum'))
qa=[];qb=[]
for cen,f in fac.items():
    k=oeR.index.map(lambda r: f.get(r,1)).values; oc=oeR.obs*k; v=k**2*oeR.obs
    rows={r:(oc[r],oeR.esp[r],v[r]) for r in oeR.index}; rows['Brasil']=(oc.sum(),oeR.esp.sum(),v.sum())
    for r,(o,es,vv) in rows.items():
        if r in ('Brasil','Norte','Nordeste'):
            se=np.sqrt(vv)/o; qa.append(dict(cen=cen,reg=r,oe=o/es,lo=o/es*np.exp(-1.96*se),hi=o/es*np.exp(1.96*se)))
    d=base.prep('principal','gap'); kk=np.where(d.alvo==1,d.regiao.map(lambda r: f.get(r,1)),1.0); d['casos2']=d.casos*kk
    for comp,fe in (('All municipalities','code_muni + ano'),('Same region','code_muni + regiao^ano')):
        m=base.fit(d,fe=fe,y='casos2'); r=base.rr(m); qb.append(dict(cen=cen,comp=comp,rr=r[0],lo=r[1],hi=r[2]))
OUT['qa']=pd.DataFrame(qa); OUT['qb']=pd.DataFrame(qb); print(OUT['qb'])
# ---- F5S A: states
y=p[p.faixa!='lt_6m'].copy()
st=y.groupby(['uf','alvo']).agg(c=('casos','sum'),pa=('pop','sum')); st['r']=st.c/(st.pa/12)
rr=(st.r.xs(1,level='alvo')/st.r.xs(0,level='alvo')).rename('rr')
w=y[y.alvo==1].groupby('code_muni')['pop'].sum().rename('w')
mm=E[['delta_coorte']].join(w,how='inner'); mm['uf']=mm.index.str[:2]; mm=mm.dropna()
sd=mm.groupby('uf').apply(lambda g: np.average(g.delta_coorte,weights=g.w)).rename('delta')
S=pd.concat([rr,sd],axis=1).reset_index()
SIG={'11':'RO','12':'AC','13':'AM','14':'RR','15':'PA','16':'AP','17':'TO','21':'MA','22':'PI','23':'CE','24':'RN','25':'PB','26':'PE','27':'AL','28':'SE','29':'BA','31':'MG','32':'ES','33':'RJ','35':'SP','41':'PR','42':'SC','43':'RS','50':'MS','51':'MT','52':'GO','53':'DF'}
REG={'1':'North','2':'Northeast','3':'Southeast','4':'South','5':'Center-West'}
S['sigla']=S.uf.map(SIG); S['reg']=S.uf.str[0].map(REG); rho,pv=stats.spearmanr(S.delta,S.rr); OUT['states']=S; OUT['spear']=(rho,pv); print(S.head(),rho,pv)
# ---- F5S B: nationwide categories
def catmod(grp,col):
    d=base.painel_ano('principal'); d=d[d.grupo==grp].merge(cats[['code_muni',col]],on='code_muni'); d=d[d[col].notna()].copy()
    d['lpa']=np.log(d.pa); d['ano']=d.ano.astype(int).astype(str); d['cc']=d[col].astype(str)
    res=[]
    for c in sorted(d.cc.unique()):
        d['x']=((d.cc==c)&(d.alvo==1)).astype(int)
    X=pd.get_dummies(d.cc).astype(int).mul(d.alvo,axis=0); X.columns=['k_'+str(i) for i in range(X.shape[1])]
    names=dict(zip(X.columns,sorted(d.cc.unique()))); d=pd.concat([d,X],axis=1)
    m=pf.fepois('casos ~ '+'+'.join(X.columns)+' | code_muni',data=d,offset='lpa',vcov={'CRV1':'code_muni'})
    for k,c in names.items():
        b,se=m.coef()[k],m.se()[k]; res.append(dict(cat=c,rr=np.exp(b),lo=np.exp(b-1.96*se),hi=np.exp(b+1.96*se)))
    return pd.DataFrame(res)
OUT['b_dtpa']=catmod('lt_6m','tt'); OUT['b_gap']=catmod('6m_4a','tg'); OUT['b_delta']=catmod('6m_4a','dc')
print(OUT['b_dtpa'],OUT['b_gap'],OUT['b_delta'])
# ---- F6S/F7S incidence differences
def dif(lact,col):
    y=p[(p.faixa=='lt_6m')==lact].merge(cats[['code_muni',col]],on='code_muni'); y=y[y[col].notna()]
    g=y.groupby(['regiao',col,'alvo'],observed=True).agg(c=('casos','sum'),pa=('pop','sum')).reset_index(); g['pa']/=12
    w=g.pivot_table(index=['regiao',col],columns='alvo',values=['c','pa'],observed=True)
    out=pd.DataFrame({'dif':1e5*(w[('c',1)]/w[('pa',1)]-w[('c',0)]/w[('pa',0)]),'ep':1e5*np.sqrt(w[('c',1)]/w[('pa',1)]**2+w[('c',0)]/w[('pa',0)]**2)})
    out['lo']=out.dif-1.96*out.ep; out['hi']=out.dif+1.96*out.ep; return out.reset_index()
OUT['f6']=dif(False,'tg'); OUT['f7']=dif(True,'tt'); print(OUT['f6']); print(OUT['f7'])
# ---- F10S
FH=['< 50%','50–79,9%','≥ 80%']
fa=[]; pint={}
for k in ['dtpa','gap','delta']:
    d=base.prep('principal',k).drop(columns=['aps'],errors='ignore').merge(a,on='code_muni'); d=d[d.cat_aps.notna()].copy()
    for c in FH:
        m=base.fit(d[d.cat_aps==c]); r=base.rr(m); fa.append(dict(exp=k,cat=c,rr=r[0],lo=r[1],hi=r[2],n=d[d.cat_aps==c].code_muni.nunique()))
    d['i1']=d.contalvo*(d.cat_aps=='< 50%'); d['i2']=d.contalvo*(d.cat_aps=='50–79,9%')
    m=base.fit(d,extra=' + i1 + i2'); 
    bb=m.coef()[['i1','i2']].values; V=m._vcov[1:3,1:3] if list(m.coef().index)[:3]==['contalvo','i1','i2'] else None; chi=float(bb@np.linalg.inv(V)@bb); pint[k]=float(stats.chi2.sf(chi,2))
OUT['fa']=pd.DataFrame(fa); OUT['pint']=pint; print(OUT['fa'],pint)
d=base.painel_ano('principal'); d=d[d.grupo=='6m_4a'].drop(columns=['aps'],errors='ignore').merge(cats[['code_muni','dc']],on='code_muni').merge(a,on='code_muni')
d=d[d.dc.notna()&d.cat_aps.notna()].copy(); d['combo']=d.dc.astype(str)+' | '+d.cat_aps.astype(str)
ref='Stable or increase | ≥ 80%'; X=pd.get_dummies(d.combo).astype(int).mul(d.alvo,axis=0); cols=[c for c in X.columns if c!=ref]
X=X[cols]; nm={f'g{i}':c for i,c in enumerate(cols)}; X.columns=list(nm); d=pd.concat([d,X],axis=1); d['lpa']=np.log(d.pa); d['ano']=d.ano.astype(int).astype(str)
m=pf.fepois('casos ~ '+'+'.join(nm)+' | code_muni + regiao^ano',data=d,offset='lpa',vcov={'CRV1':'code_muni'})
fb=[dict(combo=c,rr=np.exp(m.coef()[k]),lo=np.exp(m.coef()[k]-1.96*m.se()[k]),hi=np.exp(m.coef()[k]+1.96*m.se()[k])) for k,c in nm.items()]
fb.append(dict(combo=ref,rr=1,lo=1,hi=1)); OUT['fb']=pd.DataFrame(fb); print(OUT['fb'])
pickle.dump(OUT,open('dados/python/figdata.pkl','wb'))
