"""Typhoid figures: explicit encodings for each analytical question.
All inputs are released result tables; no new estimates or confidence intervals.
"""
from pathlib import Path
import json, sys, textwrap
from reader_language import readable, readable_figure
import numpy as np
import pandas as pd
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.ticker import FuncFormatter, MaxNLocator
from matplotlib.colors import LinearSegmentedColormap, ListedColormap
# Paths are relative to the report folder (analysis/), one level above this script.
P=Path(__file__).resolve().parent.parent
PROVINCES=pd.read_csv(P/'data/reference/province-names.csv',dtype={'code':str}).set_index('code').name_en.to_dict()
TEAL='#1F5E6B'; GOLD='#A87A22'; RUST='#B5573C'; SLATE='#81939F'; LIGHT='#D6DFE2'; INK='#283C48'
COLORS={'A01':TEAL,'A09':SLATE,'A02-A08':GOLD,'Inpatient':TEAL,'Outpatient':GOLD,'Primary care':SLATE,'Mild (I)':SLATE,'Moderate (II)':GOLD,'Severe (III)':RUST,'A01 records':TEAL,'All enteric records':SLATE,'any_a01':TEAL,'a01_main':GOLD,'a010':SLATE,'paratyphoid':RUST,'broad':TEAL,'first_field':GOLD}
LABEL={'any_a01':'Any A01','a01_main':'A01 main fields','a010':'A01.0','paratyphoid':'Paratyphoid','broad':'Any diagnosis field','first_field':'First diagnosis field','unknown_age':'Age','unknown_sex':'Sex','unknown_segment':'Membership','unknown_province':'Province','missing_weight':'Weight','inpatient':'Inpatient'}
AXIS={'weighted':'Weighted people','share':'Share (%)','pct':'Per cent','value':'Contacts per person','n':'Observed count','mean_days':'Mean stay (days)','cfr':'Inpatient deaths (%)','trillion':'IDR trillion','billion':'IDR billion','million':'IDR million per record','contact_share':'Share (%)','inpatient_pct':'Served people with inpatient contact (%)','rate_per_100k':'Recorded served people per 100,000 members','ess_pct':'Kish size / observed (%)','index':'Index (2019 = 100)'}
ORDER={'T12':['<1','1-4','5-17','18-59','60+','Unknown'],'E03':['<1','1-4','5-17','18-59','60+','Unknown'],'I02':['<1','1-4','5-17','18-59','60+','Unknown'],'D03':['Same day','1-3 days','4-7 days','8-14 days','15-365 days','Missing dates','Negative','Over 365 days'],'D04':['No previous dated discharge','Overlapping dates','0-30 days','31-90 days','Over 90 days'],'C02':['Mild (I)','Moderate (II)','Severe (III)'],'E04':['Mild (I)','Moderate (II)','Severe (III)'],'D05':['1 contact','2 contacts','3-4 contacts','5+ contacts'],'Q02':['Uncapped','Cap at p99','Cap at p95']}

def fmt(v, digits=1):
 if not np.isfinite(v):return 'Withheld'
 if 0<v<10**(-digits):return f'<{10**(-digits):.{digits}f}'
 if abs(v)>=1e6:return f'{v/1e6:.2f}m'
 if abs(v)>=1e3:return f'{v/1e3:,.1f}k'
 return f'{v:.{digits}f}' if v != int(v) else f'{int(v):,}'

def ordered(k,d,x):
 vals=list(dict.fromkeys(d[x].astype(str))); order=ORDER.get(k,[])
 return [l for l in order if l in vals]+[l for l in vals if l not in order]

def clean(ax, grid='y'):
 for s in ['top','right']:ax.spines[s].set_visible(False)
 ax.spines['left'].set_visible(True);ax.spines['bottom'].set_visible(True)
 for s in ax.spines.values():s.set_color('#111111');s.set_linewidth(1.0)
 ax.tick_params(length=4,width=1,pad=6,color='#111111',labelcolor=INK)
 ax.set_axisbelow(True)
 ax.grid(False)
 ax.grid(axis=grid,color='#E9EEF0',linewidth=.7)

def tag(artist,k):artist.set_gid('arcmark-'+k);return artist

def note(ax,k,text,xy,xytext):
 return tag(ax.annotate(text,xy=xy,xycoords='data',xytext=xytext,textcoords='axes fraction',ha='left',va='top',fontsize=13,color=INK,arrowprops={'arrowstyle':'-','color':'#81939F','lw':1},bbox={'fc':'white','ec':'none','pad':2}),k)

def axis_label(k,s):
 if k in ('F02','F04'):return 'Observed hospital records'
 if k in ('A02','A03','C01'):return 'Weighted records'
 return AXIS.get(s['y'],s['y'])

def trend(k,d,s,f,ax,half):
 x,y=s['x'],s['y']; ser=s.get('series');ser=ser if isinstance(ser,str) and ser else None
 groups=[('',d)] if not ser else list(d.groupby(ser,sort=False))
 hi=max(float(d[y].max()),.01)
 ends=[]
 for j,(lab,z) in enumerate(groups):
  z=z.sort_values(x);c=COLORS.get(lab,TEAL if j==0 else [SLATE,GOLD,RUST][(j-1)%3])
  ax.plot(z[x],z[y],color=c,lw=2.5,marker='o',ms=5 if len(groups)>1 else 6,zorder=3)
  ends.append((lab,float(z[y].iloc[-1]),c))
  if not ser:
   for i in sorted(set([0,len(z)-1,int(np.nanargmin(z[y]))])):
    a=z.iloc[i];ax.annotate(fmt(a[y],2), (a[x],a[y]),xytext=(0,10),textcoords='offset points',ha='center',color=c,weight='bold',fontsize=14)
 ax.set_xlim(2020.65 if k=='I05' else 2014.2,2024.35 if k=='I05' else (2024.5 if not ser else (2029 if half else 2026.7)))
 ax.set_xticks([2021,2022,2023,2024] if k=='I05' else [2015,2017,2019,2021,2024]);ax.set_ylim(0,hi*1.28)
 ax.set_ylabel(axis_label(k,s));ax.set_xlabel('Calendar year');ax.yaxis.set_major_formatter(FuncFormatter(lambda v,_:fmt(v)))
 ax.yaxis.set_major_locator(MaxNLocator(5))
 if ser:
  # Endpoint labels use leader lines and separated vertical positions, never a detached legend.
  ys=[]
  for lab,v,c in sorted(ends,key=lambda a:a[1]):
   pos=max(v,ys[-1]+hi*.24 if ys else hi*.10);ys.append(pos)
   txt=LABEL.get(lab,lab)
   txt=txt.replace('Hospital ','')
   ax.annotate(txt+' '+fmt(v,2),(2024,v),xytext=(2024.3,pos),fontsize=12 if half else 13,color=c,va='center',arrowprops={'arrowstyle':'-','color':c,'lw':.8})
 if k=='A06':
  tag(ax.axhline(100,color=GOLD,lw=1.2,ls=(0,(4,3))),k);ax.text(2015,103,'2019 baseline',fontsize=12,color=GOLD)
 elif not ser:
  z=d.sort_values(x);finite=z[np.isfinite(z[y])]
  v0=float(finite[y].iloc[0]) if len(finite) else np.nan;v1=float(finite[y].iloc[-1]) if len(finite) else np.nan
  first_year=int(finite[x].iloc[0]) if len(finite) else 2015
  if k=='H05':v0=float(z.loc[z[x]==2019,y].iloc[0]);first_year=2019
  if k=='I05':
   text=f'{100*(v1/v0-1):+.1f}% since {first_year}' if len(finite)>1 and v0 else 'Available years: 2021-2024'
   tag(ax.annotate(text,xy=(2022.5,hi*1.20),ha='center',fontsize=13,color=INK),k)
  else:
   text=(f'{100*(v1/v0-1):+.1f}% since '+('2019' if k=='H05' else '2015') if v0 and y not in ('ess_pct','cfr') else f'{v1-v0:+.2f} percentage points since 2015')
   tag(ax.annotate(text,xy=(2019.5,hi*1.20),ha='center',fontsize=13,color=INK),k)
  tag(ax.plot([first_year,first_year,2024,2024],[hi*1.13,hi*1.16,hi*1.16,hi*1.13],color=SLATE,lw=.9)[0],k)
 else:
  pass
 clean(ax)

def columns(k,d,s,f,ax,half):
 x,y=s['x'],s['y'];labs=ordered(k,d,x);d=d.copy();d[x]=d[x].astype(str);vals=[float(d.loc[d[x]==l,y].iloc[0]) for l in labs];pos=np.arange(len(labs))
 colors=[COLORS.get(l,TEAL if i==0 else SLATE) for i,l in enumerate(labs)]
 if k=='D03':colors=[TEAL if l in ('1-3 days','4-7 days') else SLATE for l in labs]
 if k in ('E03','E04'):colors=[RUST if np.isfinite(v) and v==np.nanmax(vals) else SLATE for v in vals]
 ax.bar(pos,vals,width=.55,color=colors,zorder=3)
 for i,v in enumerate(vals):
  if np.isfinite(v):ax.annotate(fmt(v,2 if y in ('cfr','mean_days','million') else 1),(i,v),xytext=(0,7),textcoords='offset points',ha='center',fontsize=14,weight='bold',color=colors[i])
  else:ax.text(i,0,'Withheld',rotation=90,ha='center',va='bottom',fontsize=11,color=SLATE)
 ax.set_xticks(pos);ax.set_xticklabels(['\n'.join(textwrap.wrap(readable(l),19 if half else 23)) for l in labs]);ax.set_ylim(0,max(np.nanmax(vals),.01)*1.32);ax.set_ylabel(axis_label(k,s));ax.yaxis.set_major_locator(MaxNLocator(5));ax.yaxis.set_major_formatter(FuncFormatter(lambda v,_:fmt(v)))
 if k=='F03':
  yy=max(vals)*1.16;tag(ax.plot([0,0,1,1],[yy*.97,yy,yy,yy*.97],color=SLATE,lw=1)[0],k);ax.text(.5,yy*1.03,f'Exclusive definition retains {100*vals[1]/vals[0]:.1f}%',ha='center',fontsize=13)
 elif k=='C02':
  yy=max(vals)*.40;tag(ax.plot([1,1,2,2],[yy-2,yy,yy,yy-2],color=SLATE,lw=1)[0],k);ax.text(1.5,yy+4,f'II + III: {vals[1]+vals[2]:.1f}%',ha='center',fontsize=13)
 elif k=='D03':
  v=d[d[x].isin(['1-3 days','4-7 days'])][y].sum();yy=max(vals)*1.16;tag(ax.plot([1,1,2,2],[yy-2,yy,yy,yy-2],color=SLATE,lw=1)[0],k);ax.text(1.5,yy+2,f'{v:.1f}% stay 1-7 days',ha='center',fontsize=13)
 elif k=='E04':
  tag(ax.text(.5,.96,'III: 125 of 182 deaths',transform=ax.transAxes,fontsize=12,va='top',color=INK),k)
 if k in ('T11','H04','B02','B03'):ax.set_ylim(0,110);ax.set_yticks([0,25,50,75,100])
 clean(ax)

def dots(k,d,s,f,ax,half):
 x,y=s['x'],s['y'];labs=ordered(k,d,x)
 if k in ('G01','I01','I04'):labs=d.sort_values(y,ascending=False)[x].astype(str).tolist()
 d=d.copy();d[x]=d[x].astype(str);vals=np.array([float(d.loc[d[x]==l,y].iloc[0]) for l in labs]);pos=np.arange(len(labs));hi=max(np.nanmax(vals),.01)
 for i,(l,v) in enumerate(zip(labs,vals)):
  c=COLORS.get(l,TEAL if (k=='I02' and np.isfinite(v) and v==np.nanmax(vals)) or (k!='I02' and (i==0 or k=='I01' and i<3)) else SLATE)
  if np.isfinite(v):
   ax.hlines(i,0,v,color=LIGHT,lw=2);ax.scatter(v,i,s=65,color=c,zorder=3);ax.annotate(fmt(v,2 if y=='cfr' else 1),(v,i),xytext=(8,0),textcoords='offset points',va='center',fontsize=13,color=c)
  else:ax.text(hi*.04,i,'Withheld',va='center',fontsize=12,color=SLATE)
 ax.set_yticks(pos);ax.set_yticklabels(['\n'.join(textwrap.wrap(PROVINCES.get(l,l) if k=='I01' else readable(LABEL.get(l,l)),23 if half else 34)) for l in labs]);ax.set_ylim(len(labs)-.5,-1.35);ax.set_xlim(0,hi*1.27);ax.set_xlabel(axis_label(k,s));ax.xaxis.set_major_formatter(FuncFormatter(lambda v,_:fmt(v)));ax.xaxis.set_major_locator(MaxNLocator(4))
 text=s['mark']
 if k=='Q02':
  u=float(d.loc[d[x]=='Uncapped',y].iloc[0]);v=float(d.loc[d[x]=='Cap at p99',y].iloc[0]);text=f'p99 cap: {100*(v/u-1):+.1f}% versus uncapped'
 if k=='Q02':tag(ax.text(.01,.98,text,transform=ax.transAxes,va='top',fontsize=12,color=INK),k)
 clean(ax,'x')

def composition(k,d,s,f,ax,half):
 x,y=s['x'],s['y'];ser=s.get('series');ser=ser if isinstance(ser,str) else None
 if k in ('A05','B01','C03'):
  rows=sorted(d[x].unique());cats=list(dict.fromkeys(d[ser]));matrix=np.array([[float(d.loc[(d[x]==r)&(d[ser]==c),y].iloc[0]) for c in cats] for r in rows]);rowlabs=[str(r) for r in rows]
 elif ser:
  # Demographic composition runs within each diagnostic group, not within each category.
  if k in ('T12','T13','T14','B04','C04'):
   rows=list(dict.fromkeys(d[ser]));cats=ordered(k,d,x);matrix=np.array([[float(d.loc[(d[ser]==r)&(d[x]==c),y].iloc[0]) if len(d.loc[(d[ser]==r)&(d[x]==c)]) else np.nan for c in cats] for r in rows]);rowlabs=rows
  else:
   rows=(['Uncapped','Cap at p99','Cap at p95'] if k=='Q03' else list(dict.fromkeys(d[x])));cats=list(dict.fromkeys(d[ser]));matrix=np.array([[float(d.loc[(d[x]==r)&(d[ser]==c),y].iloc[0]) for c in cats] for r in rows]);rowlabs=rows
 else:
  cats=ordered(k,d,x);matrix=np.array([[float(d.loc[d[x]==c,y].iloc[0]) for c in cats]]);rows=['2024'];rowlabs=['2024']
 # Retain absent/suppressed shares as white gaps. Never normalise the visible cells to 100.
 cs=[COLORS.get(c,[TEAL,GOLD,SLATE,RUST,'#B8C6C8','#DDE3E5'][j%6]) for j,c in enumerate(cats)]
 if k in ('T12','T14','C04','B04'):return grouped(k,d,s,f,ax,half)
 if len(rows)==1:
  # A few categories read as columns, with a shared percentage scale.
  columns(k,d,s,f,ax,half);return
 bottom=np.zeros(len(rows))
 for j,c in enumerate(cats):
  vals=matrix[:,j];ax.bar(np.arange(len(rows)),vals,bottom=bottom,color=cs[j],width=.64,label=c,zorder=3)
  if len(rows)<=3:
   for i,v in enumerate(vals):
    if np.isfinite(v) and v>=7:ax.text(i,bottom[i]+v/2,f'{v:.1f}',ha='center',va='center',color='white' if cs[j] in (TEAL,RUST,GOLD) else INK,fontsize=14,weight='bold')
  bottom+=np.nan_to_num(vals)
 ax.set_ylim(0,122);ax.set_yticks([0,25,50,75,100]);ax.set_ylabel('Share (%)');ax.set_xticks(np.arange(len(rows)));ax.set_xticklabels(rowlabs,rotation=0 if len(rows)<=5 else 45);ax.legend(loc='upper left',bbox_to_anchor=(0,1.0),frameon=False,ncol=min(3,len(cats)),fontsize=12)
 
 clean(ax)

def grouped(k,d,s,f,ax,half):
 x,y,ser=s['x'],s['y'],s['series'];labs=ordered(k,d,x);groups=list(dict.fromkeys(d[ser]));pos=np.arange(len(labs));w=.72/len(groups)
 for j,g in enumerate(groups):
  vals=[float(d.loc[(d[x].astype(str)==l)&(d[ser]==g),y].iloc[0]) if len(d.loc[(d[x].astype(str)==l)&(d[ser]==g)]) else np.nan for l in labs]
  c=COLORS.get(g,[TEAL,SLATE,GOLD][j%3]);ax.bar(pos+(j-(len(groups)-1)/2)*w,vals,width=w*.9,color=c,label=g,zorder=3)
  for i,v in enumerate(vals):
   if not np.isfinite(v) and len(d.loc[(d[x].astype(str)==labs[i])&(d[ser]==g)]):ax.text(pos[i]+(j-(len(groups)-1)/2)*w,1.5,'×',ha='center',va='bottom',color=c,fontsize=15)
  if len(labs)<=4:
   for i,v in enumerate(vals):
    if np.isfinite(v):ax.annotate(fmt(v),(pos[i]+(j-(len(groups)-1)/2)*w,v),xytext=(0,5),textcoords='offset points',ha='center',fontsize=11,color=c)
 ax.set_xlim(-.65,len(labs)-.35)
 ax.set_xticks(pos);ax.set_xticklabels(['\n'.join(textwrap.wrap(l,10 if half else 13)) for l in labs]);ax.set_ylabel(axis_label(k,s));ax.set_ylim(0,max(float(d[y].max()),1)*1.35);ax.legend(loc='upper left',bbox_to_anchor=(0,1.0),ncol=3,frameon=False,fontsize=13);ax.yaxis.set_major_locator(MaxNLocator(5))
 clean(ax)

def paired(k,d,s,f,ax,half):
 if k=='D05':
  labs=ordered(k,d,'label');cols=['person_share','contact_share'];names=['People','Contacts'];d=d.set_index('label').loc[labs];a=d[cols[0]].to_numpy();b=d[cols[1]].to_numpy();mark='Unweighted shares; the same annual cohort'
 else:
  labs=ordered(k,d,'label');a=np.array([d.loc[(d.label==l)&(d.series=='A01 records'),'pct'].iloc[0] for l in labs]);b=np.array([d.loc[(d.label==l)&(d.series=='All enteric records'),'pct'].iloc[0] for l in labs]);order=np.argsort(-b);labs=[labs[i] for i in order];a=a[order];b=b[order];names=['A01 records','All enteric'];mark='A01 is nested within all enteric records'
 pos=np.arange(len(labs));ax.hlines(pos,a,b,color=LIGHT,lw=3)
 ax.scatter(a,pos,color=TEAL,s=65,zorder=3,label=names[0]);ax.scatter(b,pos,color=GOLD,s=65,zorder=3,label=names[1])
 for i,(v1,v2) in enumerate(zip(a,b)):
  for v,c,offset in [(v1,TEAL,(-7 if v1<v2 else 7)),(v2,GOLD,(-7 if v2<v1 else 7))]:ax.annotate(fmt(v,1 if k=='D05' else 2),(v,i),xytext=(offset,0),textcoords='offset points',ha='right' if offset<0 else 'left',va='center',fontsize=12,color=c)
 hi=max(max(a),max(b));ax.set_xlim(-hi*.1,hi*1.16);ax.set_ylim(len(labs)-.5,-1.2);ax.set_yticks(pos);ax.set_yticklabels(['\n'.join(textwrap.wrap(l,31)) for l in labs]);ax.set_xlabel('Share (%)' if k=='D05' else 'Records with a co-code (%)');ax.legend(loc='upper left',bbox_to_anchor=(0,1.0),ncol=2,frameon=False,fontsize=13)
 if k=='D05':
  ratio=b[-1]/a[-1];mark=f'5+ contacts: contact share is {ratio:.1f} times person share'
 if k=='D05':tag(ax.text(.99,.15,f'5+ contacts: {ratio:.1f} times the person share',transform=ax.transAxes,ha='right',va='bottom',fontsize=11.5,color=INK),k)
 clean(ax,'x')

def waterfall(k,d,s,f,ax,half):
 a,b=d.billion.to_numpy();total=a+b;vals=[a,b,total];base=[0,a,0];cs=[RUST,TEAL,INK]
 for i,(v,start,c) in enumerate(zip(vals,base,cs)):
  ax.bar(i,v,bottom=start,width=.55,color=c,zorder=3);ax.annotate(f'{v:+.1f}',(i,start+v),xytext=(0,8 if v>=0 else -17),textcoords='offset points',ha='center',weight='bold',fontsize=15,color=c)
 ax.plot([.28,.72],[a,a],color=SLATE,lw=1);ax.plot([1.28,1.72],[total,total],color=SLATE,lw=1)
 ax.set_xticks(range(3));ax.set_xticklabels(['Record\nvolume','Mean\npayment','Net\nchange']);ax.set_ylabel('Payment change (IDR billion)');ax.set_ylim(a-70,total+150);ax.axhline(0,color=SLATE,lw=.8)
 tag(ax.text(.02,.98,'Volume offsets payment growth',transform=ax.transAxes,va='top',fontsize=12,color=INK),k);clean(ax)

def matrix(k,d,s,f,ax,half):
 if k=='Q05':
  rows=['unknown_age','unknown_sex','unknown_segment','unknown_province','missing_weight'];years=list(range(2015,2025));z=np.array([[float(d.loc[(d.series==r)&(d.yr==y),'pct'].iloc[0]) for y in years] for r in rows]);labels=[LABEL[r] for r in rows];cmap=LinearSegmentedColormap.from_list('missing',['#F0F4F5',RUST]);vmax=65
 elif k=='Q07':
  years=d.yr.tolist();z=np.array([d.available.to_numpy()]);labels=['Member\ndenominator'];cmap=ListedColormap(['#E7EDEF',TEAL]);vmax=1
 else:
  years=sorted(d.yr.unique());ser=s.get('series');rows=list(dict.fromkeys(d[ser])) if isinstance(ser,str) else [''];labels=rows if rows!=[''] else [{'Q04':'Weight\nagreement','Q06':'Non-positive\npayment'}[k]]
  z=np.array([[float(d.loc[(d.yr==y)&(d[ser]==r),s['y']].iloc[0]) if r else float(d.loc[d.yr==y,s['y']].iloc[0]) for y in years] for r in rows]);cmap=ListedColormap(['#E2ECEF']);vmax=1
 ax.grid(False)
 ax.imshow(z,cmap=cmap,vmin=0,vmax=vmax,aspect='auto')
 for i in range(len(labels)):
  for j,y in enumerate(years):
   v=z[i,j]
   text=(('Yes' if v else 'No') if k=='Q07' else ('0' if v==0 else ('<0.1' if v<.1 else f'{v:.1f}')))
   ax.text(j,i,text,ha='center',va='center',fontsize=12,color='white' if k=='Q05' and v>30 or k=='Q07' and v else INK)
 ax.set_xticks(range(len(years)));ax.set_xticklabels(years,rotation=45 if half else 0);ax.set_yticks(range(len(labels)));ax.set_yticklabels(labels);ax.tick_params(length=0,pad=8)
 for name,sp in ax.spines.items():sp.set_visible(name in ('left','bottom'));sp.set_color('#111111');sp.set_linewidth(1.0)
 ax.set_xticks(np.arange(-.5,len(years),1),minor=True);ax.set_yticks(np.arange(-.5,len(labels),1),minor=True);ax.grid(which='minor',color='white',lw=4);ax.tick_params(which='minor',length=0)
 ax.set_xlabel('Calendar year')
 text=('Cell values (%); 2022: 39,601 / 64,726 records in each of four characteristics' if k=='Q05' else s['mark'])
 tag(ax.text(0,1.16,'\n'.join(textwrap.wrap(text,58 if half else 95)),transform=ax.transAxes,fontsize=13,va='bottom',color=INK),k)

CONTEXT=json.loads((P/'data/display-context.json').read_text())

def draw_panel(k,d,s,f,ax,half=False):
 if k in ('Q04','Q05','Q06','Q07','Q08'):fun=matrix
 elif k=='H07':fun=waterfall
 elif k in ('G02','D05'):fun=paired
 elif k in ('A05','B01','C03','T11','T12','T13','T14','B04','C04','Q03'):fun=composition
 elif s['kind']=='line':fun=trend
 elif k in ('F03','C02','D01','D03','E02','E03','E04','H03','H04','H06','B02','B03'):fun=columns
 elif s['kind']=='groupbar':fun=grouped
 else:fun=dots
 draw_panel.last=fun.__name__   # the report shows the code of this function under the figure
 fun(k,d,s,f,ax,half)
 return ax

def defaults():
 plt.rcParams.update({'font.family':'Arial','font.size':14,'axes.labelsize':14,'xtick.labelsize':13,'ytick.labelsize':13,'svg.fonttype':'none','axes.labelcolor':INK,'text.color':INK,'axes.titlecolor':INK,'savefig.facecolor':'white'})

def frame(f,title,context,notes,report=False):
 """A figure keeps its identifying context when exported or detached from the document."""
 w,h=f.get_size_inches();fontsize=13 if report else 12
 f.text(.01,.985,readable(title),ha='left',va='top',fontsize=17 if report else 16,fontweight='bold')
 f.text(.01,.925,readable(context),ha='left',va='top',fontsize=fontsize)
 lines=[]
 for note_text in notes:
  lines.extend(textwrap.wrap(readable(note_text),118 if report else 143))
 y=.012+(len(lines)-1)*fontsize/(72*h)*1.14
 for line in lines:
  f.text(.01,y,line,ha='left',va='bottom',fontsize=fontsize,color=INK)
  y-=fontsize/(72*h)*1.14
 return f

def make_figure(k,d,s,size=(11,6.2),report=False,bare=False):
 """bare=True draws the plot alone (title, population and source go to the caption of the page)."""
 defaults();m=CONTEXT[k]
 if bare:size=(11,5.4) if k not in ('I01','I04') else (11,11.5)
 elif report:size=(11,6.5) if k not in ('I01','I04') else (11,13)
 f,ax=plt.subplots(figsize=size)
 draw_panel(k,d,s,f,ax,False)
 notes=[m['source']+' '+m['note'],m['definitions']]
 if k in ('Q07','I05'):notes.append('Unavailable years indicate missing annual member extracts, not zero membership.')
 elif d.select_dtypes('number').isna().any().any():notes.append('Blank/withheld cells reflect disclosure suppression (source strata n < 10); they are not zero.')
 readable_figure(f)
 if bare:
  f.tight_layout(pad=.7);return f
 f.tight_layout(rect=(0,.24,1,.84),pad=.7)
 frame(f,m['title'],m['population']+' | '+m['period'],notes,True)
 return f

def compose(keys,title,panels=None):
 """Two related results share one figure, with explicit populations on each panel."""
 defaults();f,axes=plt.subplots(1,len(keys),figsize=(13,4.65),squeeze=False)
 specs=json.loads((P/'outputs/results.json').read_text())
 for i,(k,ax) in enumerate(zip(keys,axes[0])):
  d=pd.read_csv(P/'outputs'/f'{k}.csv');s=dict(specs[k]);m=CONTEXT[k]
  if panels and k in panels:s.update(panels[k])
  draw_panel(k,d,s,f,ax,len(keys)>1)
  if len(keys)>1:ax.set_title(('A. ' if i==0 else 'B. ')+m['title'],loc='left',fontsize=13,pad=12)
  elif k=='G02':ax.legend(loc='upper left',bbox_to_anchor=(0,1.14),ncol=2,frameon=False,fontsize=13)
 notes=[]
 for i,k in enumerate(keys):
  m=CONTEXT[k];notes.append(('A: ' if i==0 else 'B: ')+m['population']+'.')
 notes.append('Source: BPJS Kesehatan regular JKN sample, Indonesia. JKN: national health insurance; A01: typhoid/paratyphoid; enteric: A01-A09.')
 if any(k in ('T14','I03','E05') for k in keys):notes.append('PBI: contribution-subsidised membership. Withheld cells (source strata n < 10) are not zero.')
 if any(k.startswith('H') for k in keys):notes.append('IDR: Indonesian rupiah. Hospital payments exclude primary-care capitation and household costs.')
 f.tight_layout(rect=(0,.24,1,.88),pad=.6,w_pad=2)
 frame(f,title,'; '.join(('A: ' if i==0 else 'B: ')+CONTEXT[k]['period'] for i,k in enumerate(keys)),notes)
 return f


def geography_panels(d):
 """Two aligned log-dot panels retain all province codes and a common scale."""
 plt.rcParams.update({'font.family':'Arial','font.size':13,'svg.fonttype':'none'})
 f,axes=plt.subplots(1,2,figsize=(13,4.0));d=d.sort_values('weighted',ascending=False).reset_index(drop=True)
 top3=set(d.label.astype(str).iloc[:3]);share=100*d.weighted.iloc[:3].sum()/d.weighted.sum()
 for ax,z in zip(axes,[d.iloc[:17],d.iloc[17:]]):
  ax.set_xscale('log');ax.set_xlim(800,900000);ax.set_ylim(len(z)-.4,-.7)
  for j,(_,row) in enumerate(z.iterrows()):
   c=TEAL if row.name<3 else SLATE;ax.scatter(row.weighted,j,s=27,color=c,zorder=3);ax.annotate(fmt(row.weighted),(row.weighted,j),xytext=(6,0),textcoords='offset points',va='center',fontsize=11,color=c)
  ax.set_yticks(range(len(z)));ax.set_yticklabels([PROVINCES[str(v)] for v in z.label],fontsize=11);ax.set_xticks([1000,10000,100000]);ax.set_xticklabels(['1k','10k','100k']);ax.set_xlabel('Weighted people (log scale)',fontsize=12);ax.set_ylabel('',fontsize=12);clean(ax,'x');ax.tick_params(pad=3);ax.minorticks_off()
 tag(axes[0].text(0,1.04,f'Largest three provinces: {share:.1f}%',transform=axes[0].transAxes,fontsize=12,color=INK), 'I01')
 tag(axes[1].text(0,1.04,'Same scale in both panels; counts are not disease risks',transform=axes[1].transAxes,fontsize=12,color=INK), 'I01')
 f.tight_layout(pad=.6,w_pad=2);return f


def internal_checks(root):
 plt.rcParams.update({'font.family':'Arial','font.size':13,'svg.fonttype':'none'})
 root=Path(root);years=list(range(2015,2025));q4=pd.read_csv(root/'Q04.csv').set_index('yr');q6=pd.read_csv(root/'Q06.csv').set_index('yr');q7=pd.read_csv(root/'Q07.csv').set_index('yr');q8=pd.read_csv(root/'Q08.csv')
 labels=['Weight discordance (%)','Non-positive payments (%)','Member denominator present','Inpatient count difference','Outpatient count difference','Primary-care count difference']
 values=[q4.loc[years,'discordant_pct'].tolist(),q6.loc[years,'pct'].tolist(),q7.loc[years,'available'].tolist()]+[q8[q8.series==s].set_index('yr').loc[years,'change'].tolist() for s in ['Inpatient','Outpatient','Primary care']]
 z=np.zeros((6,10));z[2]=q7.loc[years,'available'].to_numpy()
 f,ax=plt.subplots(figsize=(13,4));ax.grid(False);ax.imshow(z,cmap=ListedColormap(['#EEF2F3',TEAL]),vmin=0,vmax=1,aspect='auto')
 for i in range(6):
  for j in range(10):
   v=values[i][j];label=('Yes' if v else 'No') if i==2 else fmt(v)
   ax.text(j,i,label,ha='center',va='center',fontsize=13,color='white' if z[i,j] else INK)
 ax.set_xticks(range(10));ax.set_xticklabels(years);ax.set_yticks(range(6));ax.set_yticklabels(labels);ax.tick_params(length=0,pad=9)
 for name,sp in ax.spines.items():sp.set_visible(name in ('left','bottom'));sp.set_color('#111111');sp.set_linewidth(1.0)
 ax.set_xticks(np.arange(-.5,10,1),minor=True);ax.set_yticks(np.arange(-.5,6,1),minor=True);ax.grid(which='minor',color='white',lw=4);ax.tick_params(which='minor',length=0)
 tag(ax.text(0,1.10,'Count difference = current extraction minus earlier extraction; internal agreement is not external validation',transform=ax.transAxes,fontsize=12,color=INK),'Q04-Q06-Q07-Q08')
 f.tight_layout(pad=.7);return f

if __name__=='__main__':
 # python py/figures.py <id> [--framed]   one figure; python py/figures.py --all   every result with a figure.json.
 # Bare figure (the plot alone; title, population and source are in the caption of the page) to outputs/figures/<id>.svg,
 # or, with --framed, the figure with its own title and notes to outputs/<id>.svg (slides and stand-alone use).
 framed='--framed' in sys.argv
 ids=sorted(p.name[:-12] for p in (P/'outputs').glob('*.figure.json')) if sys.argv[1]=='--all' else [sys.argv[1]]
 for k in ids:
  s=json.loads((P/'outputs'/f'{k}.figure.json').read_text());d=pd.read_csv(P/'outputs'/f'{k}.csv')
  f=make_figure(k,d,s,report=True,bare=not framed)
  if framed:target=P/'outputs'/f'{k}.svg'
  else:
   (P/'outputs'/'figures').mkdir(exist_ok=True);target=P/'outputs'/'figures'/f'{k}.svg'
  f.savefig(target,format='svg',metadata={'Date':None});plt.close(f)
  if len(ids)==1:print(draw_panel.last)
