S=[]
for s in range(32):
 r=s>>2;f=2*(s&3)+(r&1);st=[]
 for d in range(4):
  dr=1-2*(d//2);df=2*(d&1)-1
  nr,nf=r+dr,f+df
  st.append(nr*4+(nf>>1)if 0<=nr<8 and 0<=nf<8 else -1)
 S.append(st)
J=[[(S[s][d],S[S[s][d]][d])if S[s][d]>=0 and S[S[s][d]][d]>=0 else None for d in range(4)]for s in range(32)]
MP=(9,9,9,9,3,3,3,-1,2,6,6,6,10,14,14,6,11,19,19,15,21,21,21,17,30,34,34,34,0,0,0,-4)
KP=(0,2,3,1,2,4,3,1,2,4,5,3,4,6,5,3,3,5,6,4,3,5,4,2,1,3,4,2,1,3,2,0)
MR=[(7-(s>>2))*4+(s&3)for s in range(32)]
KV=290;INF=10**9;CAP=12000
X=Exception
def gen(b,sd):
 cp=[];qp=[]
 for s,p in enumerate(b):
  if not p or p>>2!=sd:continue
  ds=range(4)if p&3==2 else(0,1)if sd==0 else(2,3)
  def dfs(cs,cb,path,cap):
   ext=0
   for dd in ds:
    jj=J[cs][dd]
    if jj and cb[jj[0]]and cb[jj[0]]>>2!=sd and not cb[jj[1]]:
     ext=1;pc=cb[jj[0]];cb[jj[0]]=0;cb[jj[1]]=cb[cs];cb[cs]=0;path.append(jj[1]);cap.append((jj[0],pc))
     if cb[jj[1]]&3==1 and(jj[1]>=28 if sd==0 else jj[1]<4):cp.append((tuple(path),tuple(cap)))
     else:dfs(jj[1],cb,path,cap)
     path.pop();cap.pop();cb[cs]=cb[jj[1]];cb[jj[1]]=0;cb[jj[0]]=pc
   if not ext and len(path)>1:cp.append((tuple(path),tuple(cap)))
  for d in ds:
   j=J[s][d]
   if j and b[j[0]]and b[j[0]]>>2!=sd and not b[j[1]]:
    dfs(s,list(b),[s],[]);break
  for d in ds:
   t=S[s][d]
   if t>=0 and not b[t]:qp.append(((s,t),()))
 return cp if cp else qp
def ev(b,sd):
 sc=0;mt=0;n=0
 for s,p in enumerate(b):
  if not p:continue
  n+=1;c=p>>2;g=1 if c==sd else-1;i=s if c==0 else MR[s]
  w=KV if p&3==2 else 100;mt+=g*w
  if p&3==2:sc+=g*(w+KP[i])
  else:sc+=g*(w+MP[i])
 return sc+mt*(24-n)//96
def mk(b,m):
 path,cap=m;pc=b[path[0]];b[path[0]]=0
 for sq,_ in cap:b[sq]=0
 cr=pc&3==1 and(path[-1]>=28 if pc>>2==0 else path[-1]<4)
 b[path[-1]]=pc+1 if cr else pc
 return pc,cr
def un(b,m,u):
 path,cap=m;pc,cr=u;b[path[-1]]=0
 for sq,p in cap:b[sq]=p
 b[path[0]]=pc
TT={};KL={};N=[0]
def prio(b,sd,tm,ply,m):
 if tm and m==tm:return(3,0)
 if m[1]:return(2,sum(290 if p&3==2 else 100 for _,p in m[1]))
 if KL.get(ply)==m[0]:return(1,0)
 if b[m[0][0]]&3==1:return(0,MP[m[0][-1]if sd==0 else MR[m[0][-1]]]-MP[m[0][0]if sd==0 else MR[m[0][0]]])
 return(0,0)
def ab(b,sd,q,dep,a,be,ply):
 if q>=40:return 0
 ms=gen(b,sd)
 if not ms:return -100000+ply
 if dep<=0 and not ms[0][1]:return ev(b,sd)
 N[0]+=1
 if N[0]>CAP:raise X
 tm=None
 if dep>0:
  key=(bytes(b),sd,q);hit=TT.get(key)
  if hit:
   tm=hit[3]
   if hit[0]>=dep:
    if hit[1]==0:return hit[2]
    if hit[1]==1:a=max(a,hit[2])
    else:be=min(be,hit[2])
    if a>=be:return hit[2]
 ms.sort(key=lambda m:prio(b,sd,tm,ply,m),reverse=True)
 bs=-INF;bm=None;a0=a
 for m in ms:
  u=mk(b,m)
  try:v=-ab(b,sd^1,0 if m[1]else q+1,dep-1 if dep>0 else 0,-be,-a,ply+1)
  finally:un(b,m,u)
  if v>bs:bs=v;bm=m
  if v>a:a=v
  if a>=be:
   if not m[1]:KL[ply]=m[0]
   break
 if dep>0:TT[key]=(dep,0 if a0<bs<be else 1 if bs>a0 else 2,bs,bm)
 return bs
def best(b,sd,q):
 if len(TT)>300000:TT.clear()
 KL.clear();N[0]=0
 ms=gen(b,sd)
 if len(ms)==1:return ms[0]
 ms.sort(key=lambda m:prio(b,sd,None,0,m),reverse=True)
 bm=ms[0];dep=1
 try:
  while dep<=64:
   sv=bm;bs=-INF;a=-INF
   for m in ms:
    u=mk(b,m)
    try:v=-ab(b,sd^1,0 if m[1]else q+1,dep-1,-INF,-a if a>-INF else INF,1)
    finally:un(b,m,u)
    if v>bs:bs=v;sv=m
    if v>a:a=v
   bm=sv;dep+=1
 except X:pass
 return bm
import json,os,urllib.request as R
U=os.environ["MAKEFUN_ENV_URL"]
def post(p,d):
 r=R.Request(U+p,data=json.dumps(d).encode(),headers={"content-type":"application/json"})
 return json.loads(R.urlopen(r).read())
NM=[chr(97+2*(s&3)+(s>>2&1))+str((s>>2)+1)for s in range(32)]
while 1:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  f=g["position"].split();b=[".bB..wW".index(c)for c in f[0]]
  mv="".join(NM[s]for s in best(b,0 if f[1]=="b"else 1,int(f[2]))[0])
  if mv not in g["legal_moves"]:mv=max(g["legal_moves"],key=len)
  g=post("/move",{"game":g["game"],"move":mv})
