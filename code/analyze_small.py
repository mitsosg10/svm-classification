import numpy as np, pandas as pd, argparse
from data import load_dataset, add_data_args, stratified_subset
from features import PCA
from libsvm.svmutil import svm_load_model, svm_predict
p=argparse.ArgumentParser(); add_data_args(p)
a=p.parse_args(['--dataset','libsvm','--train-file','data/covtype.scale01.bz2'])
ds=load_dataset(a); names=ds.class_names
Xf,yf=stratified_subset(ds.X_train,ds.y_train,4900,0); Xt,yt=stratified_subset(ds.X_test,ds.y_test,2100,0)
pca=PCA(0.90).fit(Xf)
for tag,run,tr in [('PCA','small7k_cv',pca.transform),('raw','small7k_nopca_cv',lambda X:X)]:
    m=svm_load_model(f'results/covtype.scale01/{run}/svm_rbf.model')
    pred,_,_=svm_predict(yt.astype(float),np.ascontiguousarray(tr(Xt),dtype=float),m,'-q'); pred=np.array(pred).astype(int)
    print('==',tag,'acc',np.mean(pred==yt))
    cm=pd.crosstab(pd.Series(yt,name='true'),pd.Series(pred,name='pred'))
    off=[(cm.loc[i,j],names[i],names[j]) for i in cm.index for j in cm.columns if i!=j]
    for c,i,j in sorted(off,reverse=True)[:4]: print('  conf',i,'->',j,c)
    for k in range(7): 
        n=(yt==k).sum(); print('  recall',names[k],n,'%.1f'%(100*np.mean(pred[yt==k]==k)))
    if tag=='PCA':
        Z=tr(Xf); Zt=tr(Xt); mu=np.stack([Z[yf==k].mean(0) for k in range(7)]); sd=Z.std(0)
        wrong=np.where(pred!=yt)[0]
        dt=np.linalg.norm((Zt[wrong]-mu[yt[wrong]])/sd,axis=1); dp=np.linalg.norm((Zt[wrong]-mu[pred[wrong]])/sd,axis=1)
        print('  wrong: median dist own %.2f pred %.2f; share closer to pred %.2f'%(np.median(dt),np.median(dp),np.mean(dp<dt)))
