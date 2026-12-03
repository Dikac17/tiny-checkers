import json,os,sys
from urllib.request import Request,urlopen
from urllib.error import HTTPError
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("MAKEFUN_ENV_URL is not set")
R=[i//4 for i in range(32)];F=[(i%4)*2+i//4%2 for i in range(32)]
N=["abcdefgh"[F[i]]+str(R[i]+1) for i in range(32)]
D=[(-1,-1),(-1,1),(1,-1),(1,1)]
T=[-1]*128;J=[-1]*128
for i in range(32):
 for d in range(4):
  a=R[i]+D[d][0];b=F[i]+D[d][1]
  if 0<=a<8 and 0<=b<8:T[i*4+d]=a*4+b//2
  a+=D[d][0];b+=D[d][1]
  if 0<=a<8 and 0<=b<8:J[i*4+d]=a*4+b//2
RB=[0,3,7,12,18,28,45,0];CB=[-4,0,3,5,5,3,0,-4];KR=[-3,0,3,6,6,3,0,-3]
PM=[RB[R[i]]+CB[F[i]] for i in range(32)]
PK=[KR[R[i]]+CB[F[i]] for i in range(32)]
TT={};ND=[0];NB=10000
class X(Exception):pass
def E(B,s,q):
 m=0;t=0
 for i,p in enumerate(B):
  if p==1:m+=100+PM[i];t+=100
  elif p==2:m+=185+PK[i];t+=185
  elif p==3:m-=100+PM[31-i];t-=100
  elif p==4:m-=185+PK[31-i];t-=185
 v=m if s==0 else -m;l=t if s==0 else -t
 if l>60:v-=q*2
 elif l<-60:v+=q
 return v
def gen(B,s):
 C=[]
 def dfs(i,p,pa,ca):
  f=0;ds=(0,1,2,3) if p==2 or p==4 else (2,3) if p==1 else (0,1)
  for d in ds:
   m=T[i*4+d];l=J[i*4+d]
   if m>=0 and l>=0 and B[l]==0 and B[m] and (B[m]<3)!=(s==0):
    f=1;v=B[m];B[m]=0;B[i]=0;B[l]=p
    if (p==1 and l>=28) or (p==3 and l<4):C.append((pa+(l,),ca+((m,v),),p))
    else:dfs(l,p,pa+(l,),ca+((m,v),))
    B[l]=0;B[i]=p;B[m]=v
  if not f and len(pa)>1:C.append((pa,ca,p))
 Q=[]
 for i,p in enumerate(B):
  if p and (p<3)==(s==0):
   dfs(i,p,(i,),())
   ds=(0,1,2,3) if p==2 or p==4 else (2,3) if p==1 else (0,1)
   for d in ds:
    t=T[i*4+d]
    if t>=0 and B[t]==0:Q.append(((i,t),(),p))
 return C or Q
def ap(B,mv):
 pa,ca,p=mv;B[pa[0]]=0
 for x,_ in ca:B[x]=0
 e=pa[-1];B[e]=p+1 if (p==1 and e>=28) or (p==3 and e<4) else p
def un(B,mv):
 pa,ca,p=mv;B[pa[-1]]=0;B[pa[0]]=p
 for x,v in ca:B[x]=v
def S(B,s,d,a,b,q,pl):
 ND[0]+=1
 if ND[0]>NB:raise X
 k=(bytes(B),s);e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  elif e[2]==2:b=min(b,e[1])
  if a>=b:return e[1]
 M=gen(B,s)
 if not M:return -99900+pl
 if d<=0 and(d<=-10 or not M[0][1]):return E(B,s,q)
 a0=a;bm=None;bs=-10**9
 ttm=e[3] if e else None
 M.sort(key=lambda mv:(-sum(v for _,v in mv[1])-(9999 if mv==ttm else 0)))
 for mv in M:
  ap(B,mv);v=-S(B,1-s,d-1,-b,-a,q+1 if not mv[1] else 0,pl+1);un(B,mv)
  if v>bs:bs=v;bm=mv
  if v>a:a=v
  if a>=b:break
 TT[k]=(d,bs,2 if bs<=a0 else 1 if bs>=b else 0,bm)
 return bs
def nm(mv):return ''.join(N[x] for x in mv[0])
def choose(pos,legal):
 f=pos.split();B=[".bBwW".index(c) for c in f[0]];s=0 if f[1]=='b' else 1;q=int(f[2])
 M=gen(B,s)
 if len(M)==1:return nm(M[0])
 mp={nm(mv):mv for mv in M}
 if set(mp)!=set(legal):return legal[0]
 TT.clear();ND[0]=0
 n=sum(1 for p in B if p);Dp=11 if n<=8 else 9
 mat=0
 for p in B:
  if p:mat+=(100 if p in(1,3) else 185)*(1 if (p<3)==(s==0) else -1)
 ahead=mat>60
 sc=[(mv,-10**9) for mv in M];best=M[0]
 for d in range(1,Dp+1):
  try:
   ns=[]
   for mv,_ in sc:
    ap(B,mv);v=-S(B,1-s,d-1,-10**9,10**9,q+1 if not mv[1] else 0,1);un(B,mv);ns.append((mv,v))
   ns.sort(key=lambda z:-z[1]);sc=ns;best=sc[0][0]
  except X:break
 bs=sc[0][1]
 if ahead and q>=15:
  cand=[(mv,v+len(mv[1])*5+(2 if mv[2] in(1,3) and (s==0)==(R[mv[0][-1]]>R[mv[0][0]]) else 0)) for mv,v in sc if v>=bs-25]
  if cand:best=max(cand,key=lambda z:z[1])[0]
 return nm(best)
def post(p,body):
 r=Request(U+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 try:
  with urlopen(r) as z:return json.load(z)
 except HTTPError as e:return {"_err":e.code}
while 1:
 g=post("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  try:mv=choose(g["position"],g["legal_moves"])
  except Exception:mv=g["legal_moves"][0]
  h=post("/move",{"game":g["game"],"move":mv})
  if "_err" in h:h=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
  g=h
 print("game",g.get("game"),g.get("outcome"),g.get("reason"),file=sys.stderr)
