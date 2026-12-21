"""Regenerate publication figures from the existing aggregate R7 results only.
No patient-level data, refitting or new inferential calculations."""
from pathlib import Path
import sys
import numpy as np
import pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch
from matplotlib.lines import Line2D
from matplotlib.ticker import PercentFormatter, MultipleLocator
BASE=Path(__file__).resolve().parent
if len(sys.argv) != 3:
    raise SystemExit("Usage: python draw_figures.py <local R7_publication_summary.csv> <local output directory>")
OUT=Path(sys.argv[2])
OUT.mkdir(parents=True,exist_ok=True)
D=pd.read_csv(sys.argv[1])
F=pd.read_csv(BASE/'cohort_flow_counts.csv')
M,E='MIMIC-IV','eICU'
B,O='#17647A','#B75D36'
C={M:B,E:O}
plt.rcParams.update({'font.family':'Liberation Sans','font.size':7,'pdf.fonttype':42,'ps.fonttype':42,'svg.fonttype':'none','axes.labelsize':7,'axes.titlesize':7,'axes.linewidth':0.7,'lines.linewidth':1.2,'xtick.labelsize':6.5,'ytick.labelsize':6.5,'xtick.major.width':0.6,'ytick.major.width':0.6,'xtick.major.size':2.5,'ytick.major.size':2.5,'legend.fontsize':6.5,'legend.frameon':False,'savefig.facecolor':'white','hatch.linewidth':0.5})
def fig(w,h):return plt.figure(figsize=(w/25.4,h/25.4),facecolor='white')
def save(f,name):
 for ext in ['pdf','svg','png','tiff']:
  kwargs={'dpi':600} if ext in ['png','tiff'] else {}
  if ext=='tiff':kwargs['pil_kwargs']={'compression':'tiff_lzw'}
  f.savefig(OUT/f'{name}.{ext}',**kwargs)
 plt.close(f)
def axis(a): 
 for s in ['top','right']:a.spines[s].set_visible(False)
 a.tick_params(direction='out')
def panel(a,t):a.text(-.15,1.055,t,transform=a.transAxes,fontsize=8,fontweight='bold',ha='left',va='bottom')
# cohort flow
f=fig(170,145)
a=f.add_axes([.015,.025,.97,.95]);a.axis('off');a.set_xlim(0,1);a.set_ylim(0,1)
def box(x,y,w,h,s,fill='#FFFFFF',edge='#8B969B',fs=6.6,weight='normal'):
 p=FancyBboxPatch((x-w/2,y-h/2),w,h,boxstyle='round,pad=0.004,rounding_size=0.009',fc=fill,ec=edge,lw=.75)
 a.add_patch(p);a.text(x,y,s,ha='center',va='center',fontsize=fs,color='#17262C',fontweight=weight,linespacing=1.19)
def ar(x,y,yy,x2=None):
 a.add_patch(FancyArrowPatch((x,y),(x if x2 is None else x2,yy),arrowstyle='-|>',mutation_scale=5,linewidth=.65,color='#6A757A'))
for i,r in F.iterrows():
 x=.25+i*.50; col=C[r.cohort]; title=['MIMIC-IV: development cohort','eICU-CRD: exploratory evaluation'][i]
 a.text(x-.226,.974,'ab'[i],size=8,weight='bold',ha='left',va='top')
 a.text(x,.974,title,size=7,weight='bold',ha='center',va='top',color=col)
 steps=[(0.885,'Adult AMI ICU stays'+ ('\nFirst eligible ICU stay' if i==0 else '\nStrict AMI admission/diagnosis criteria')+f'\nn = {r.base:,}'),
 (0.745,f'After documented prior/early AF/AFL exclusion\nn = {r.after_prior:,}'),
 (0.605,('Eligible charted AF/AFL candidates' if i==0 else 'Eligible diagnosis-offset AF/AFL candidates')+f'\nn = {r.candidates:,}'),
 (0.465,f'After original 24-h observation rule\nn = {r.observed:,}'),
 (0.315,f'Corrected analysis cohort\nn = {r.final_n:,}')]
 for j,(y,s) in enumerate(steps):box(x,y,.453,.09,s,fill='#EAF1F3' if j==4 else '#F7F8F8',edge=col if j==4 else '#A7B0B3',weight='bold' if j==4 else 'normal')
 for j,label in enumerate([f'Excluded: {r.base-r.after_prior:,}',f'Not eligible candidates: {r.after_prior-r.candidates:,}',f'Observation rule not met: {r.candidates-r.observed}',('Death before index: 1' if i==0 else 'Discharge chronology: 3')]):
  y1,y2=steps[j][0],steps[j+1][0];ar(x,y1-.049,y2+.049);a.text(x+.015,(y1+y2)/2,label,ha='left',va='center',size=6.0,color='#48565C',bbox={'facecolor':'white','edgecolor':'none','pad':.3})
 half=.113
 # branch via separate line below reason
 a.plot([x-half,x+half],[.174,.174],c='#6A757A',lw=.65)
 a.plot([x,x],[.266,.174],c='#6A757A',lw=.65)
 for j,(n,label) in enumerate([(r.events,'Composite event'),(r.final_n-r.events,'No composite event')]):
  xx=x+(-half if j==0 else half);ar(xx,.174,.139);box(xx,.083,.212,.101,f'{label}\n{n:,} ({100*n/r.final_n:.1f}%)',fill='#E7F0F2' if j==0 else '#F3F3F3',edge=col if j==0 else '#A7B0B3',fs=6.6,weight='bold' if j==0 else 'normal')
 assert r.events<=r.final_n<=r.observed<=r.candidates<=r.after_prior<=r.base
save(f,'Fig1_Study_design_and_cohort_flow')
# ROC sorted by THRESHOLD; fpr/tpr stay paired
f=fig(85,88);a=f.add_axes([.18,.17,.75,.75]);axis(a)
a.plot([0,1],[0,1],color='#A2A2A2',ls=':',lw=.8,zorder=0)
for c in [M,E]:
 g=D[(D.analysis=='roc_fixed_grid')&(D.cohort==c)].pivot(index='comparator',columns='metric',values='estimate').sort_index(ascending=False)
 assert len(g)==201 and np.all(np.diff(g.index)<0)
 assert (np.diff(g.fpr)>=-1e-10).all() and (np.diff(g.tpr)>=-1e-10).all()
 assert np.allclose(g.iloc[0],[0,0]) and np.allclose(g.iloc[-1],[1,1])
 auc=D[(D.analysis=='verification')&(D.cohort==c)&(D.metric=='auc')].estimate.item()
 a.plot(g.fpr,g.tpr,color=C[c],ls='-' if c==M else '--',label=f'{c if c==M else "eICU-CRD"}: {auc:.3f}')
a.set(xlim=(0,1),ylim=(0,1),xlabel='False-positive rate',ylabel='True-positive rate')
a.set_xticks(np.linspace(0,1,6));a.set_yticks(np.linspace(0,1,6));a.set_aspect('equal')
a.legend(loc='lower right',title='AUC',title_fontsize=6.6,handlelength=2.5,borderaxespad=.6)
save(f,'Fig2_ROC_final_model')
# quintiles and calibration points
Q=D[D.analysis=='risk_quintile'].pivot(index=['cohort','model','n','events'],columns='metric',values='estimate').reset_index()
Q['model']=Q.model.astype(int)
assert np.allclose(Q.observed_rate,Q.events/Q.n,atol=1e-7)
f=fig(85,89);a=f.add_axes([.18,.17,.75,.75]);axis(a)
a.plot([0,1],[0,1],color='#A2A2A2',ls=':',lw=.8,zorder=0,label='Identity')
for c in [M,E]:
 g=Q[Q.cohort==c].sort_values('model');assert len(g)==5
 a.plot(g.mean_pred,g.observed_rate,marker='o' if c==M else 's',markersize=4.0,mec=C[c],mfc='white',mew=1,color=C[c],ls='-' if c==M else '--',label=c if c==M else 'eICU-CRD')
a.set(xlim=(0,1),ylim=(0,1),xlabel='Mean predicted risk',ylabel='Observed event rate')
a.set_xticks(np.linspace(0,1,6));a.set_yticks(np.linspace(0,1,6));a.set_aspect('equal');a.legend(loc='upper left',handlelength=2.2,borderaxespad=.5)
save(f,'Fig3_Calibration_final_model')
f=fig(170,91);a=f.add_axes([.105,.175,.875,.685]);axis(a)
for i,c in enumerate([M,E]):
 g=Q[Q.cohort==c].sort_values('model');assert g.n.sum()==(738 if c==M else 212) and g.events.sum()==(243 if c==M else 39)
 xx=np.arange(1,6)+(i-.5)*.36
 bars=a.bar(xx,g.observed_rate,width=.33,color=C[c] if i==0 else '#FFFFFF',edgecolor=C[c],lw=.8,hatch=None if i==0 else '////',label=c if c==M else 'eICU-CRD')
 for x,(_,r) in zip(xx,g.iterrows()):
  a.text(x,r.observed_rate+.021,f'{100*r.observed_rate:.1f}%\n{int(r.events)}/{int(r.n)}',ha='center',va='bottom',fontsize=6.3,color='#18242B',linespacing=1.15)
a.set(xlim=(.45,5.55),ylim=(0,.82),xticks=np.arange(1,6),xticklabels=[f'Q{i}' for i in range(1,6)],xlabel='Within-cohort predicted-risk quintile',ylabel='Observed event rate (%)')
a.set_yticks(np.arange(0,.81,.2));a.yaxis.set_major_formatter(PercentFormatter(1,decimals=0))
a.legend(loc='upper left',bbox_to_anchor=(0,1.14),ncol=2,handlelength=1.5,columnspacing=1.6)
save(f,'Fig4_Risk_quintiles_final_model')
# decision curves
style={
'clinical_8':(B,'-',1.45,'Clinical model (8)'),
'hemodynamic_5':('#548B65','-.',1.1,'Hemodynamics + count (5)'),
'vaso_only_1':(O,(0,(3.8,1.7)),1.2,'Agent count only (1)'),
'clinical_8_intercept_updated':(B,(0,(1.2,1.7)),1.25,'Clinical model, intercept updated'),
'all_positive':('#898989',(0,(5,2.5)),.85,'Classify all'),
'none_positive':('#333333',':',.95,'Classify none')}
f=fig(170,95); a1=f.add_axes([.10,.315,.40,.60]);a2=f.add_axes([.575,.315,.40,.60])
for a,c,l in [(a1,M,'a'),(a2,E,'b')]:
 axis(a);panel(a,l);a.set_title(c if c==M else 'eICU-CRD',weight='bold',pad=5)
 for model,(color,ls,lw,label) in style.items():
  g=D[(D.analysis=='decision_curve')&(D.cohort==c)&(D.model==model)].sort_values('comparator')
  if g.empty:continue
  assert len(g)==60 and np.allclose(g.comparator,np.arange(1,61)/100)
  a.plot(g.comparator,g.estimate,c=color,ls=ls,lw=lw,label=label,zorder=2 if 'positive' not in model else 1)
 a.set(xlim=(.01,.60),ylim=(-.12,.35),xlabel='Threshold probability')
 a.set_xticks(np.arange(.1,.61,.1));a.set_yticks(np.arange(-.1,.31,.1));a.tick_params(axis='both',pad=2)
a1.set_ylabel('Net benefit');a2.set_yticklabels([])
handles=[Line2D([0],[0],color=c,ls=s,lw=w,label=l) for c,s,w,l in style.values()]
f.legend(handles=handles,loc='lower center',bbox_to_anchor=(.52,.045),ncol=2,handlelength=2.9,columnspacing=1.6,labelspacing=.7)
save(f,'Fig5_Decision_curve_final_model')
print('PASS: paired monotonic ROC (201 thresholds/cohort), 10 quintiles and 660 DCA points, all exported.')
