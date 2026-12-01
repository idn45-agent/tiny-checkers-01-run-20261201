import json,os,urllib.request
U=os.environ["MAKEFUN_ENV_URL"]
def nb(q,k):
 r=q>>2;f=(q&3)*2+(r&1);o=[]
 for a,b in((1,-1),(1,1),(-1,-1),(-1,1)):
  x=r+k*a;y=f+k*b;o.append(x*4+(y>>1) if 0<=x<8 and 0<=y<8 else -1)
 return o
S=[];J=[];MP=[];KP=[]
for q in range(32):
 S.append(nb(q,1));J.append(nb(q,2))
 r=q>>2;f=(q&3)*2+(r&1);v=[0,0,2,4,7,11,16,0][r]
 if 2<=r<=5 and 2<=f<=5:v+=3
 if f in(0,7):v-=1
 if r==0:v+=8 if f in(2,6) else 4 if f==4 else 0
 MP.append(v);KP.append(3*(min(f,7-f)+min(r,7-r))-6)
WM=[MP[(7-(q>>2))*4+(q&3)] for q in range(32)]
DD=((0,1),(2,3),(0,1,2,3))
MATE=100000;BUDGET=5000;GP=0
TT={};ND=[0];LIM=[0]
class A(Exception):pass
def jm(s,q,k,sd,oc,th,t,out):
 a=0
 for d in DD[2 if k else sd]:
  l=J[q][d]
  if l<0 or oc>>l&1:continue
  m=S[q][d]
  if th>>m&1==0:continue
  a=1;c=t|1<<m
  if not k and (sd==0 and l>=28 or sd==1 and l<4):out.append((s,l,c,1))
  else:jm(s,l,k,sd,oc&~(1<<m),th&~(1<<m),c,out)
 if not a and t:out.append((s,q,t,0))
def gn(B,W,K,sd):
 us=B if sd==0 else W;th=W if sd==0 else B;oc=B|W;out=[];m=us
 while m:
  b=m&-m;q=b.bit_length()-1;m^=b;jm(q,q,bool(K&b),sd,oc^b,th,0,out)
 if out:return out
 m=us
 while m:
  b=m&-m;q=b.bit_length()-1;m^=b;k=bool(K&b)
  for d in DD[2 if k else sd]:
   t=S[q][d]
   if t>=0 and not oc>>t&1:out.append((q,t,0,1 if not k and (sd==0 and t>=28 or sd==1 and t<4) else 0))
 return out
def ev(B,W,K):
 s=mt=n=0
 for m,sg,P in((B,1,MP),(W,-1,WM)):
  while m:
   b=m&-m;q=b.bit_length()-1;m^=b;n+=1
   if K&b:v=250+KP[q];mt+=sg*250
   else:v=100+P[q];mt+=sg*100
   s+=sg*v
 return s+int(mt*(24-n)/96)
def cd(B,W,K,sd,m,q):
 f,t,c,cr=m
 if sd==0:nB=(B&~(1<<f))|(1<<t);nW=W&~c
 else:nW=(W&~(1<<f))|(1<<t);nB=B&~c
 nK=K&~c
 if K>>f&1:nK=nK&~(1<<f)|(1<<t)
 elif cr:nK|=1<<t
 return nB,nW,nK,sd^1,0 if c else q+1
def sr(B,W,K,sd,q,dep,al,be,pl):
 ND[0]+=1
 if LIM[0] and ND[0]>LIM[0]:raise A
 if q>=40:return 0
 mv=gn(B,W,K,sd)
 if not mv:return -MATE+pl
 if GP+pl>=400:return 0
 if dep<=0 and not mv[0][2]:
  v=ev(B,W,K);return v if sd==0 else -v
 key=(B,W,K,sd,q);e=TT.get(key);tt=-1
 if e and e[0]>=dep:
  s=e[1];s=s-pl if s>99872 else s+pl if s<-99872 else s
  if e[2]==1 or e[2]==2 and s>=be or e[2]==3 and s<=al:return s
  tt=e[3]
 if len(mv)>1:mv.sort(key=lambda m:-(m[0]*32+m[1]==tt)*100000-m[2].bit_count()*1000-m[3]*500)
 best=-MATE-1;bm=mv[0];a0=al
 for m in mv:
  nB,nW,nK,ns,nq=cd(B,W,K,sd,m,q)
  s=-sr(nB,nW,nK,ns,nq,dep-1,-be,-al,pl+1)
  if s>best:best=s;bm=m
  if s>al:al=s
  if al>=be:break
 TT[key]=(dep,best+pl if best>99872 else best-pl if best<-99872 else best,3 if best<=a0 else 2 if best>=be else 1,bm[0]*32+bm[1])
 return best
def pm(s,B,W,K,sd):
 sq=[(ord(s[i+1])-49)*4+((ord(s[i])-97)>>1) for i in range(0,len(s),2)];f=sq[0];t=sq[-1];c=0
 for a,b in zip(sq,sq[1:]):
  if abs(b-a)>6:
   for d in range(4):
    if J[a][d]==b:c|=1<<S[a][d]
 cr=1 if not K>>f&1 and (sd==0 and t>=28 or sd==1 and t<4) else 0
 return (f,t,c,cr)
def ch(B,W,K,sd,q,legal):
 rm=[pm(s,B,W,K,sd) for s in legal]
 if len(rm)==1:return legal[0]
 order=rm[:];best=rm[0]
 for d in range(1,13):
  LIM[0]=0 if d==1 else BUDGET;ND[0]=0
  try:
   al=-MATE-1;sc=[]
   for m in order:
    nB,nW,nK,ns,nq=cd(B,W,K,sd,m,q)
    s=-sr(nB,nW,nK,ns,nq,d-1,-MATE-1,-al,1)
    sc.append((s,m))
    if s>al:al=s
   sc.sort(reverse=True);order=[m for s,m in sc];best=order[0]
   if sc[0][0]>=99872:break
  except A:break
 return dict(zip(rm,legal)).get(best,legal[0])
def post(p,body):
 try:
  with urllib.request.urlopen(urllib.request.Request(U+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})) as r:return json.load(r)
 except Exception:sys.exit(p)
def mk(p):
 B=W=K=0
 for i,c in enumerate(p[:32]):
  v='.bBwW'.find(c)
  if v:
   if v<3:B|=1<<i
   else:W|=1<<i
   if v%2==0:K|=1<<i
 return B,W,K
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  ps=g["position"];B,W,K=mk(ps);sd=1 if ps[33]=='w' else 0;GP=g["plies"]
  try:mv=ch(B,W,K,sd,int(ps[35:]),g["legal_moves"])
  except Exception:mv=g["legal_moves"][0]
  g=post("/move",{"game":g["game"],"move":mv})
