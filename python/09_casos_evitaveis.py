import sys; sys.path.insert(0,'python')
import pandas as pd, numpy as np, warnings; warnings.filterwarnings('ignore')
import base
e=pd.read_pickle('dados/python/expo_coorte.pkl'); base.cob=e
EXP=dict(base.EXP); EXP.update({'gap':('6m_4a','gap_coorte',1),'gap_old':('6m_4a','nao_vac',1),'dtpa':('lt_6m','dtpa_coorte',-1),'dtpa_old':('lt_6m','dtpa_2324',-1)}); base.EXP=EXP
def prevent(e_, delta_fun, clip=True):
    d=base.prep('principal',e_); m=base.fit(d)
    b=m.coef()['contalvo']; se=m.se()['contalvo']
    obs=d[d.alvo==1].groupby('code_muni').casos.sum()
    mun=e.set_index('code_muni').loc[obs.index]
    D=delta_fun(mun)/10
    if clip: D=D.clip(lower=0)
    out=[]
    for bb in (b, b-1.96*se, b+1.96*se):
        out.append((obs*(1-np.exp(-bb*D))).sum())
    return round(out[0]), round(out[1]), round(out[2]), int(obs[D.notna()].sum())
print('gap old', prevent('gap_old', lambda m: m.nao_vac-(100-m.dtp_pre)))
print('gap old noclip', prevent('gap_old', lambda m: m.nao_vac-(100-m.dtp_pre),clip=False))
print('dtpa old', prevent('dtpa_old', lambda m: 80-m.dtpa_2324))
print('gap new', prevent('gap', lambda m: m.gap_coorte-(100-m.dtp_pre)))
print('gap new noclip', prevent('gap', lambda m: m.gap_coorte-(100-m.dtp_pre),clip=False))
print('dtpa new', prevent('dtpa', lambda m: 80-m.dtpa_coorte))
