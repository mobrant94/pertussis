import sys; sys.path.insert(0,'python')
import pandas as pd, numpy as np, pyreadr, matplotlib
matplotlib.use('Agg'); import matplotlib.pyplot as plt
from matplotlib.ticker import FixedLocator, FuncFormatter, NullLocator
from scipy import stats
from PIL import Image
import base
plt.rcParams.update({'font.family':'Liberation Serif','font.size':9,'axes.spines.top':False,'axes.spines.right':False,'axes.linewidth':.7,'axes.titleweight':'bold','axes.titlesize':9.5,'axes.titlelocation':'left'})
S="saidas/"
def save(fig,name):
    fig.savefig(f'figuras/rrcp/{name}.png',dpi=300,facecolor='white',bbox_inches='tight',pad_inches=.08)
    Image.open(f'figuras/rrcp/{name}.png').convert('L').save(f'figuras/rrcp/{name}.jpg',quality=95,dpi=(300,300)); plt.close(fig)
C3=['#b0b0b0','#6e6e6e','#000000']; M3=['o','s','^']
REGS=[('Sul','South'),('Sudeste','Southeast'),('Centro-Oeste','Center-West'),('Nordeste','Northeast'),('Norte','North')]
# ---- 1S
r=pd.concat([pd.read_csv(S+f'rr_mensal_{y}.csv').assign(ano=y) for y in (2024,2025)])
FX=[('total','< 5 years'),('lt_6m','< 6 months'),('6_11m','6–11 months'),('1_4a','1–4 years')]
MES=['Jan','Feb','Mar','Apr','May','Jun','Jul','Aug','Sep','Oct','Nov','Dec']
fig,axs=plt.subplots(1,4,figsize=(7.6,3.6),sharey=True,gridspec_kw=dict(wspace=.08))
for ax,(f,l) in zip(axs,FX):
    for j,(y,c,m,mfc) in enumerate([(2024,'k','o','k'),(2025,'#7a7a7a','s','white')]):
        d=r[(r.faixa==f)&(r.ano==y)]
        yy=13-d.mes+(0.18 if j==0 else -0.18)
        ax.errorbar(d.rr,yy,xerr=[d.rr-d.lo,d.hi-d.rr],fmt=m,color=c,mfc=mfc,ms=3.8,lw=.9,capsize=1.5,label=str(y) if ax is axs[0] else None)
    ax.axvline(1,ls='--',color='0.5',lw=.8); ax.set_xscale('log'); ax.xaxis.set_major_locator(FixedLocator([.05,.2,1,5])); ax.xaxis.set_minor_locator(NullLocator())
    ax.xaxis.set_major_formatter(FuncFormatter(lambda v,p: f'{v:g}')); ax.set_title(l)
    ax.set_yticks(range(1,13)); ax.set_yticklabels(MES[::-1])
fig.text(.5,-.01,'Rate ratio vs 2016–2019 (log scale)',ha='center'); fig.legend(loc='lower center',bbox_to_anchor=(.5,-.1),ncol=2,frameon=False)
save(fig,'Figure_1S')
# ---- 2S
tf=pd.read_csv(S+'taxa_anual_faixa.csv'); tr=pd.read_csv(S+'taxa_anual_regiao.csv')
fig,(a,b)=plt.subplots(1,2,figsize=(7.6,3.4),gridspec_kw=dict(wspace=.3))
for ax in (a,b): ax.axvspan(2024.5,2025.5,color='0.92',lw=0)
for (f,l),c,m in zip([('lt_6m','< 6 months'),('6_11m','6–11 months'),('1_4a','1–4 years')],C3[::-1],M3):
    d=tf[tf.faixa==f]; a.plot(d.ano,d.taxa,marker=m,color=c,ms=3.5,lw=1.2,label=l)
a.set_yscale('log'); a.yaxis.set_major_formatter(FuncFormatter(lambda v,p: f'{v:g}')); a.set_title('A. By age group'); a.set_ylabel('Cases per 100,000 person-years (log scale)')
RS=[('Sul','South','#000000','o','-'),('Sudeste','Southeast','#555555','s','-'),('Centro-Oeste','Center-West','#8a8a8a','^','--'),('Nordeste','Northeast','#000000','D',':'),('Norte','North','#9a9a9a','v','-.')]
for rg,l,c,m,ls in RS:
    d=tr[tr.regiao==rg]; b.plot(d.ano,d.taxa,marker=m,color=c,ms=3.5,lw=1.1,ls=ls,label=l,mfc='white' if c=='#000000' and m=='D' else c)
b.set_title('B. By region (< 5 years)'); b.set_ylabel('Cases per 100,000 person-years')
for ax in (a,b):
    ax.set_xticks(range(2010,2026)); ax.set_xticklabels([str(y)[2:] for y in range(2010,2026)]); ax.set_xlabel('Year')
    ax.legend(loc='upper center',bbox_to_anchor=(.5,-.18),ncol=3,frameon=False,fontsize=8)
save(fig,'Figure_2S')
# ---- 3S
p=base.painel.copy(); p['g']=p.faixa.astype(str)
def inc(mask,years):
    d=p[mask].groupby('g').agg(c=('casos','sum'),pa=('pop','sum')); d['pa']/=12
    d['r']=1e5*d.c/d.pa; d['lo']=1e5*stats.chi2.ppf(.025,2*d.c)/2/d.pa; d['hi']=1e5*stats.chi2.ppf(.975,2*(d.c+1))/2/d.pa; return d
PER=[('2016–2019 (annual mean)',p.ano.between(2016,2019),'#b0b0b0','o'),('Jul 2024–Dec 2025',p.data>='2024-07-01','#000000','s'),('2024',p.ano==2024,'#6e6e6e','^'),('2025 (preliminary)',p.ano==2025,'#9a9a9a','D')]
fig,ax=plt.subplots(figsize=(6.4,3.8))
G=[('lt_6m','< 6 months'),('6_11m','6–11 months'),('1_4a','1–4 years')]
for j,(l,mk,c,m) in enumerate(PER):
    d=inc(mk,None)
    for i,(g,gl) in enumerate(G):
        x=i+(j-1.5)*.16; v=d.loc[g]
        ax.errorbar(x,v.r,yerr=[[v.r-v.lo],[v.hi-v.r]],fmt=m,color=c,ms=5,lw=1.1,mfc='white' if m=='D' else c,label=l if i==0 else None)
        ax.annotate(f'{v.r:.1f}',(x,v.hi),xytext=(0,3),textcoords='offset points',ha='center',fontsize=7,color='0.2')
ax.set_xticks(range(3)); ax.set_xticklabels([g[1] for g in G]); ax.set_xlabel('Age group'); ax.set_ylabel('Incidence (cases per 100,000 person-years)')
ax.grid(axis='y',color='0.92',lw=.5); ax.set_axisbelow(True); ax.set_ylim(0,None)
ax.legend(loc='upper center',bbox_to_anchor=(.5,-.17),ncol=4,frameon=False,fontsize=8)
save(fig,'Figure_3S')
# ---- 8S
e=pd.read_pickle('dados/python/expo_coorte.pkl')[['code_muni','dtp_pan','nv_1923']]
a=pyreadr.read_r(base.P+'aps_mun.rds')[None][['code_muni','cat_aps']]
reg=p[['code_muni','regiao']].drop_duplicates()
m=e.merge(a,on='code_muni').merge(reg,on='code_muni').dropna(subset=['dtp_pan','cat_aps','nv_1923'])
def wm(g):
    w=g.nv_1923; y=g.dtp_pan; mu=np.average(y,weights=w); se=np.sqrt((w**2*(y-mu)**2).sum())/w.sum(); return pd.Series({'m':mu,'lo':mu-1.96*se,'hi':mu+1.96*se,'n':len(g)})
FH=['< 50%','50–79,9%','≥ 80%']; NFH={'< 50%':390,'50–79,9%':763,'≥ 80%':4417}
out=[m.groupby('cat_aps').apply(wm).assign(reg='Brasil').reset_index()]+[m[m.regiao==r].groupby('cat_aps').apply(wm).assign(reg=r).reset_index() for r,_ in REGS]
o=pd.concat(out); print(o[o.reg=='Brasil'])
fig,axs=plt.subplots(1,6,figsize=(7.8,3.6),sharey=True,gridspec_kw=dict(wspace=.12))
for ax,(r,rl) in zip(axs,[('Brasil','Brazil')]+REGS):
    d=o[o.reg==r].set_index('cat_aps')
    for k,h in enumerate(FH):
        v=d.loc[h]; ax.errorbar(k,v.m,yerr=[[v.m-v.lo],[v.hi-v.m]],fmt=M3[k],color=C3[k],ms=5,lw=1.1)
        ax.annotate(f'{v.m:.0f}',(k,v.hi),xytext=(0,3),textcoords='offset points',ha='center',fontsize=7,color='0.2')
    ax.set_title(rl); ax.set_xticks([]); ax.set_xlim(-.6,2.6); ax.grid(axis='y',color='0.92',lw=.5); ax.set_axisbelow(True)
    if ax is not axs[0]: ax.spines['left'].set_visible(False); ax.tick_params(left=False)
axs[0].set_ylabel('DTP coverage, 2019–2023 (%)')
for k,h in enumerate(FH): axs[2].plot([],[],M3[k],color=C3[k],label=f'{h.replace(",",".")} ({NFH[h]:,} municipalities)')
axs[2].legend(loc='upper center',bbox_to_anchor=(1.1,-.06),ncol=3,frameon=False,title='FHS coverage (2017–2020)',fontsize=8)
save(fig,'Figure_8S')
# ---- 9S
pp=base.recorte('principal'); y=pp[pp.faixa!='lt_6m'].merge(a,on='code_muni'); y=y[y.cat_aps.notna()]
g=y.groupby(['regiao','cat_aps','alvo'],observed=True).agg(c=('casos','sum'),pa=('pop','sum')).reset_index(); g['pa']/=12
w=g.pivot_table(index=['regiao','cat_aps'],columns='alvo',values=['c','pa'],observed=True)
D=pd.DataFrame({'dif':1e5*(w[('c',1)]/w[('pa',1)]-w[('c',0)]/w[('pa',0)]),'ep':1e5*np.sqrt(w[('c',1)]/w[('pa',1)]**2+w[('c',0)]/w[('pa',0)]**2)}).reset_index()
D['lo']=D.dif-1.96*D.ep; D['hi']=D.dif+1.96*D.ep; print(D)
fig,axs=plt.subplots(1,5,figsize=(7.6,3.6),sharey=True,gridspec_kw=dict(wspace=.12))
for ax,(r,rl) in zip(axs,REGS):
    d=D[D.regiao==r].set_index('cat_aps')
    for k,h in enumerate(FH):
        v=d.loc[h]; ax.errorbar(k,v.dif,yerr=[[v.dif-v.lo],[v.hi-v.dif]],fmt=M3[k],color=C3[k],ms=5,lw=1.1)
    ax.axhline(0,color='0.4',lw=.7); ax.set_title(rl); ax.set_xticks([]); ax.set_xlim(-.6,2.6); ax.grid(axis='y',color='0.92',lw=.5); ax.set_axisbelow(True)
    if ax is not axs[0]: ax.spines['left'].set_visible(False); ax.tick_params(left=False)
axs[0].set_ylabel('Incidence difference\nJul 2024–Dec 2025 − 2016–2019\n(cases per 100,000 person-years)')
for k,h in enumerate(FH): axs[2].plot([],[],M3[k],color=C3[k],label=f'{h.replace(",",".")} ({NFH[h]:,} municipalities)')
axs[2].legend(loc='upper center',bbox_to_anchor=(.5,-.06),ncol=3,frameon=False,title='FHS coverage (2017–2020)',fontsize=8)
save(fig,'Figure_9S')
print('ok')
