import pickle, numpy as np, pandas as pd, matplotlib
matplotlib.use('Agg'); import matplotlib.pyplot as plt
from matplotlib.ticker import FixedLocator, FuncFormatter, NullLocator
from PIL import Image
plt.rcParams.update({'font.family':'Liberation Serif','font.size':9,'axes.spines.top':False,'axes.spines.right':False,
  'axes.linewidth':.7,'xtick.major.width':.6,'ytick.major.width':.6,'axes.titleweight':'bold','axes.titlesize':9.5,'axes.titlelocation':'left'})
O=pickle.load(open('dados/python/figdata.pkl','rb'))
MINUS='−'
def f(x,d=0): s=f'{x:,.{d}f}'; return s.replace('-',MINUS)
def save(fig,name):
    fig.savefig(f'figuras/rrcp/{name}.png',dpi=300,facecolor='white',bbox_inches='tight',pad_inches=.08)
    im=Image.open(f'figuras/rrcp/{name}.png').convert('L'); im.save(f'figuras/rrcp/{name}.jpg',quality=95,dpi=(300,300)); plt.close(fig)
G=['#1a1a1a','#7a7a7a','#b8b8b8']; MK=['o','s','^']
def logax(ax,ticks,axis='x',d=2):
    (ax.set_xscale if axis=='x' else ax.set_yscale)('log')
    a=ax.xaxis if axis=='x' else ax.yaxis
    a.set_major_locator(FixedLocator(ticks)); a.set_minor_locator(NullLocator()); a.set_major_formatter(FuncFormatter(lambda v,p: f'{v:.{d}f}'))
def eb(ax,x,y,lo,hi,c='k',m='o',ms=4.5,horiz=True,mfc=None):
    if horiz: ax.errorbar(x,y,xerr=[[x-lo],[hi-x]],fmt=m,color=c,ms=ms,lw=1.1,capsize=2.5,mfc=mfc or c,mec=c)
    else: ax.errorbar(x,y,yerr=[[y-lo],[hi-y]],fmt=m,color=c,ms=ms,lw=1.1,capsize=0,mfc=mfc or c,mec=c)

# ---------------- Figure 4 (main)
g=O['f4']['gap']; t=O['f4']['dtpa']
rows=[('< 6 months\n(maternal Tdap ≥ 80%)',t),('6 months–4 years\n(DTP coverage gap at\n2010–2014 level)',g)]
fig=plt.figure(figsize=(8.2,2.2)); ax=fig.add_axes([0.22,0.22,0.36,0.6])
for i,(lab,v) in enumerate(rows):
    pct=[100*x/v[3] for x in v[:3]]; eb(ax,pct[0],i,pct[1],pct[2],c='k' if i else '#6a6a6a',m='o' if i else 's',ms=6)
    for xx,txt in ((1.22,f'{f(pct[0],1)} ({f(pct[1],1)} to {f(pct[2],1)})'),(1.72,f'{f(v[0])} ({f(v[1])} to {f(v[2])})'),(2.08,f(v[3]))):
        ax.text(xx,i,txt,transform=ax.get_yaxis_transform(),ha='center',va='center',fontsize=8.5)
for xx,txt in ((1.22,'Preventable fraction,\n% (95% CI)'),(1.72,'Preventable cases\n(95% CI)'),(2.08,'Confirmed\ncases')):
    ax.text(xx,1.55,txt,transform=ax.get_yaxis_transform(),ha='center',va='bottom',fontsize=8.5,fontweight='bold')
ax.axvline(0,color='0.45',lw=.7); ax.set_yticks([0,1]); ax.set_yticklabels([r[0] for r in rows]); ax.set_ylim(-.6,1.5)
ax.set_xlim(-5,25); ax.set_xticks(range(-5,26,5)); ax.xaxis.set_major_formatter(FuncFormatter(lambda v,p: f(v)+'%'))
ax.grid(axis='x',color='0.9',lw=.5); ax.set_axisbelow(True); ax.set_xlabel('Cases preventable with higher coverage (%)')
save(fig,'Figure_4')

# ---------------- Figure 4S
qa=O['qa']; qb=O['qb']; CEN=list(dict.fromkeys(qa.cen))
fig,(a1,a2)=plt.subplots(1,2,figsize=(7.4,3.4),gridspec_kw=dict(width_ratios=[1.15,1],wspace=.06))
y0=np.arange(len(CEN))[::-1]
for j,(r,lab) in enumerate([('Brasil','Brazil'),('Nordeste','Northeast'),('Norte','North')]):
    d=qa[qa.reg==r].set_index('cen').loc[CEN]
    for k,c in enumerate(CEN):
        eb(a1,d.oe[c],y0[k]+(1-j)*.22,d.lo[c],d.hi[c],c=G[j],m=MK[j])
    a1.plot([],[],MK[j],color=G[j],label=lab)
a1.axvline(1,ls='--',color='0.5',lw=.8); logax(a1,[0.5,1,2,3],d=1); a1.set_yticks(y0); a1.set_yticklabels(CEN)
a1.set_xlabel('Observed / expected cases\nJul 2024–Dec 2025 (log scale)'); a1.legend(loc='upper center',bbox_to_anchor=(.5,-.22),ncol=3,frameon=False)
a1.set_title('A',loc='left',x=-0.75)
for j,(cmp,c,m) in enumerate([('All municipalities','#8a8a8a','o'),('Same region','k','s')]):
    d=qb[qb.comp==cmp].set_index('cen').loc[CEN]
    for k,cc in enumerate(CEN): eb(a2,d.rr[cc],y0[k]+(.5-j)*.3,d.lo[cc],d.hi[cc],c=c,m=m)
    a2.plot([],[],m,color=c,label=cmp)
a2.axvline(1,ls='--',color='0.5',lw=.8); logax(a2,[0.7,0.8,0.9,1.0,1.1,1.2]); a2.set_yticks(y0); a2.set_yticklabels([])
a2.set_xlabel('RR of the increase per 10 pp\nof DTP coverage gap'); a2.legend(loc='upper center',bbox_to_anchor=(.5,-.22),ncol=2,frameon=False)
a2.set_title('B',loc='left')
for a in (a1,a2): a.grid(axis='y',color='0.92',lw=.5); a.set_axisbelow(True); a.set_ylim(-.6,len(CEN)-.4)
save(fig,'Figure_4S')

# ---------------- Figure 5S
S=O['states']; rho,pv=O['spear']; cu=O['cuts']
fig=plt.figure(figsize=(7.6,5.6)); a1=fig.add_axes([0.07,0.17,0.40,0.72])
RM={'North':('o','#1a1a1a'),'Northeast':('s','#777777'),'Southeast':('^','#1a1a1a'),'South':('D','#b0b0b0'),'Center-West':('v','#555555')}
x=S.delta.values; yl=np.log10(S.rr.values); b1,b0=np.polyfit(x,yl,1); xs=np.linspace(x.min(),x.max(),100)
n=len(x); res=yl-(b0+b1*x); s=np.sqrt((res**2).sum()/(n-2)); se=s*np.sqrt(1/n+(xs-x.mean())**2/((x-x.mean())**2).sum())
from scipy import stats; tq=stats.t.ppf(.975,n-2)
a1.fill_between(xs,10**(b0+b1*xs-tq*se),10**(b0+b1*xs+tq*se),color='0.9',lw=0); a1.plot(xs,10**(b0+b1*xs),color='0.3',lw=1)
a1.axhline(1,ls='--',color='0.55',lw=.8)
for rg,(m,c) in RM.items():
    d=S[S.reg==rg]; a1.scatter(d.delta,d.rr,marker=m,color=c,s=22,label=rg,zorder=3,edgecolor='k',linewidth=.4)
for _,r in S.iterrows(): a1.annotate(r.sigla,(r.delta,r.rr),xytext={'TO':(6,-11),'AM':(8,-12),'PI':(-8,5),'CE':(8,5)}.get(r.sigla,(0,5)),textcoords='offset points',ha='center',fontsize=7)
logax(a1,[0.3,1,3,10],axis='y',d=1); a1.set_xlabel('Change in DTP coverage (pp), cohorts at risk\nvs 2010–2014'); a1.set_ylabel('RR Jul 2024–Dec 2025 vs 2016–2019, 6 months–4 years')
a1.set_title(f'A. States (Spearman ρ = {f(rho,2)}; p = {pv:.2f})'); a1.legend(loc='upper center',bbox_to_anchor=(.5,-.13),ncol=3,frameon=False,fontsize=8)
g1,g2,gn=cu['gap']; t1,t2,tn=cu['dtpa']; dn=cu['delta']
blocks=[('< 6 months: maternal Tdap 2024',O['b_dtpa'],[('1',f'Lowest coverage (T1)\n< {t1}%; {tn[0]:,} municipalities'),('2',f'Intermediate (T2)\n{t1}–{t2}%; {tn[1]:,} municipalities'),('3',f'Highest coverage (T3)\n≥ {t2}%; {tn[2]:,} municipalities')]),
        ('6 months–4 years: DTP coverage gap',O['b_gap'],[('3',f'Largest gap (T3)\n≥ {g2}%; {gn[2]:,} municipalities'),('2',f'Intermediate (T2)\n{g1}–{g2}%; {gn[1]:,} municipalities'),('1',f'Smallest gap (T1)\n< {g1}%; {gn[0]:,} municipalities')]),
        ('6 months–4 years: change in DTP',O['b_delta'],[('Decline ≥ 10 pp',f'Decline ≥ 10 pp\n{dn["Decline ≥ 10 pp"]:,} municipalities'),('Decline < 10 pp',f'Decline < 10 pp\n{dn["Decline < 10 pp"]:,} municipalities'),('Stable or increase',f'Stable or increase\n{dn["Stable or increase"]:,} municipalities')])]
for i,(tit,d,labs) in enumerate(blocks):
    ax=fig.add_axes([0.75,0.67-i*0.27,0.23,0.18]); d=d.set_index('cat')
    for k,(c,l) in enumerate(labs): eb(ax,d.rr[c],2-k,d.lo[c],d.hi[c])
    ax.set_yticks([2,1,0]); ax.set_yticklabels([l for _,l in labs],fontsize=7.5); ax.set_ylim(-.5,2.5); ax.axvline(1,ls='--',color='0.5',lw=.8)
    logax(ax,[1,2,3,5],d=1); ax.set_xlim(.65,6.5); ax.set_title(tit,fontsize=8.5,x=-0.9 if False else 0,loc='left')
    if i==2: ax.set_xlabel('RR Jul 2024–Dec 2025 vs 2016–2019 (log scale)')
fig.text(0.53,0.93,'B. Municipalities nationwide, without regard to region',fontweight='bold',fontsize=9.5)
save(fig,'Figure_5S')

# ---------------- Figure 6S / 7S
REGS=[('Sul','South'),('Sudeste','Southeast'),('Centro-Oeste','Center-West'),('Nordeste','Northeast'),('Norte','North')]
def difplot(d,col,labs,leg,ylab,name):
    fig,axs=plt.subplots(1,5,figsize=(7.6,3.6),sharey=True,gridspec_kw=dict(wspace=.12))
    for ax,(r,rl) in zip(axs,REGS):
        dd=d[d.regiao==r].set_index(col)
        for k in (1,2,3):
            if k in dd.index: eb(ax,k,dd.dif[k],dd.lo[k],dd.hi[k],c=G[2-(k-1)] if False else ['#b0b0b0','#6e6e6e','#000000'][k-1],m=MK[k-1],horiz=False,ms=5)
        ax.axhline(0,color='0.4',lw=.7); ax.set_xticks([]); ax.set_xlim(.4,3.6); ax.set_title(rl); ax.grid(axis='y',color='0.92',lw=.5); ax.set_axisbelow(True)
        if ax is not axs[0]: ax.spines['left'].set_visible(False); ax.tick_params(left=False)
    axs[0].set_ylabel(ylab)
    for k in (1,2,3): axs[2].plot([],[],MK[k-1],color=['#b0b0b0','#6e6e6e','#000000'][k-1],label=labs[k-1])
    axs[2].legend(loc='upper center',bbox_to_anchor=(.5,-.06),ncol=1,frameon=False,title=leg)
    save(fig,name)
difplot(O['f6'],'tg',[f'Lower tertile (< {g1}%; {gn[0]:,} municipalities)',f'Middle tertile ({g1}–{g2}%; {gn[1]:,} municipalities)',f'Upper tertile (≥ {g2}%; {gn[2]:,} municipalities)'],
        'DTP coverage gap in the cohorts at risk','Incidence difference\nJul 2024–Dec 2025 − 2016–2019\n(cases per 100,000 person-years)','Figure_6S')
difplot(O['f7'],'tt',[f'Lower tertile (< {t1}%; {tn[0]:,} municipalities)',f'Middle tertile ({t1}–{t2}%; {tn[1]:,} municipalities)',f'Upper tertile (≥ {t2}%; {tn[2]:,} municipalities)'],
        'Maternal Tdap coverage (2024)','Incidence difference, < 6 months\nJul 2024–Dec 2025 − 2016–2019\n(cases per 100,000 person-years)','Figure_7S')

# ---------------- Figure 10S
fa=O['fa']; pint=O['pint']; FH=['≥ 80%','50–79,9%','< 50%']
fig=plt.figure(figsize=(7.6,6.2))
tits={'dtpa':'< 6 months: per 10 pp lower maternal Tdap','gap':'6 months–4 years: per 10 pp larger DTP coverage gap','delta':'6 months–4 years: per 10 pp decline in DTP'}
for i,k in enumerate(['dtpa','gap','delta']):
    ax=fig.add_axes([0.2,0.71-i*0.3,0.3,0.17]); d=fa[fa.exp==k].set_index('cat')
    for j,c in enumerate(FH): eb(ax,d.rr[c],2-j,d.lo[c],d.hi[c])
    ax.set_yticks([2,1,0]); ax.set_yticklabels([f'{c.replace(",",".")} (n = {d.n[c]:,})' for c in FH],fontsize=8); ax.set_ylim(-.5,2.5)
    ax.axvline(1,ls='--',color='0.5',lw=.8); logax(ax,[0.8,0.9,1.0,1.1,1.25,1.5]); ax.set_xlim(.75,1.6)
    ax.set_title(f'{tits[k]}\n(p for interaction = {pint[k]:.3f})',fontsize=8.5)
    if i==2: ax.set_xlabel('Ratio of increases, Jul 2024–Dec 2025 (log scale)')
    if i==1: ax.set_ylabel('FHS coverage')
fig.text(0.01,0.95,'A. Association with vaccination coverage by FHS coverage',fontweight='bold',fontsize=9.5)
ax=fig.add_axes([0.66,0.2,0.32,0.67]); fb=O['fb'].copy(); fb[['dc','fh']]=fb.combo.str.split(r' \| ',expand=True)
DC=['Stable or increase','Decline < 10 pp','Decline ≥ 10 pp']; FHo=['< 50%','50–79,9%','≥ 80%']; CF=['#000000','#7a7a7a','#b8b8b8']; MF=['o','s','^']
for j,h in enumerate(FHo):
    for i,c in enumerate(DC):
        r=fb[(fb.dc==c)&(fb.fh==h)].iloc[0]; eb(ax,i+(j-1)*.22,r.rr,r.lo,r.hi,c=CF[j],m=MF[j],horiz=False,ms=5)
    n={'< 50%':390,'50–79,9%':763,'≥ 80%':4417}[h]; ax.plot([],[],MF[j],color=CF[j],label=f'{h.replace(",",".")} ({n:,} municipalities)')
ax.axhline(1,ls='--',color='0.5',lw=.8); logax(ax,[0.6,1,2,3,5],axis='y',d=1); ax.set_xticks(range(3)); ax.set_xticklabels(['Stable or\nincrease','Decline\n< 10 pp','Decline\n≥ 10 pp'],fontsize=8)
ax.set_xlabel('Change in DTP coverage, cohorts at risk vs 2010–2014'); ax.set_ylabel('Ratio of increases, Jul 2024–Dec 2025\n(ref.: stable/increasing DTP and FHS ≥ 80%)')
ax.legend(loc='upper center',bbox_to_anchor=(.45,-.17),frameon=False,title='FHS coverage',fontsize=8)
fig.text(0.56,0.95,'B. 6 months–4 years: change in DTP × FHS coverage',fontweight='bold',fontsize=9.5)
save(fig,'Figure_10S')

# ---------------- Figures 1–3: grayscale versions of the R figures (07_figuras.R, 07b_figuras_clinicas.R)
for i,src in {1:'fig1_fluxograma',2:'clin1_curva_epidemica',3:'fig4_decomposicao_excesso'}.items():
    im=Image.open(f'figuras/{src}.png').convert('L'); im.save(f'figuras/rrcp/Figure_{i}.jpg',quality=95,dpi=(300,300))
print('ok')
