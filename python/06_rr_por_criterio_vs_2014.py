exec(open("python/05_incidencia_e_rr.py").read().split("out=[]")[0])
rows=[]
d=janela([2014],pd.Timestamp("2024-07-01"),pd.Timestamp("2025-12-01"))
for est,sub,y in [("lab",d,"casos_lab"),("nlab",d,"casos_nlab")]:
    r=nb_rr(sub,y); rows.append((est,r, round(1e5*sub[sub.alvo==0][y].sum()/(sub[sub.alvo==0]["pop"].sum()/12),1), int(sub[sub.alvo==0][y].sum())))
for f in ["lt_6m","6_11m","1_4a"]:
    s=d[(d.faixa==f)&(d.alvo==0)]; rows.append((f,None,None,int(s.casos.sum())))
for r in sorted(d.regiao.unique()):
    s=d[(d.regiao==r)&(d.alvo==0)]; rows.append((r,None,None,int(s.casos.sum())))
s=d[d.alvo==0]; rows.append(("total",None,None,int(s.casos.sum())))
for x in rows: print(x)
