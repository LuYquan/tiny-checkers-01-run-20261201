import os,json
from urllib.request import urlopen as W,Request as R
M=10**5;KV=130;BG=20000
L=lambda q:q.bit_length()-1
SB=[[]for _ in range(32)];SW=[[]for _ in range(32)];SK=[[]for _ in range(32)]
JB=[[]for _ in range(32)];JW=[[]for _ in range(32)];JK=[[]for _ in range(32)]
PM=[0]*32;PK=[0]*32
for s in range(32):
 r=s>>2;c=s&3;f=c*2+(r&1)
 PM[s]=(0,0,2,4,7,11,16,0)[r]+3*(2<=r<=5 and 2<=f<=5)-(f in(0,7))+((8 if f in(2,6)else 4 if f==4 else 0)if r==0 else 0)
 PK[s]=3*(min(f,7-f)+min(r,7-r))-6
 for dr,df in((1,1),(1,-1),(-1,1),(-1,-1)):
  a=r+dr;b=f+df
  if 0<=a<8 and 0<=b<8:
   t=a*4+(b>>1);SK[s].append(t)
   if dr>0:SB[s].append(t)
   else:SW[s].append(t)
   a+=dr;b+=df
   if 0<=a<8 and 0<=b<8:
    u=a*4+(b>>1);JK[s].append((u,t))
    if dr>0:JB[s].append((u,t))
    else:JW[s].append((u,t))
def df(s,em,oc,pa,cp,kg,JM,sd,R):
 J=JK[s] if kg else JM[s];x=0
 for u,t in J:
  if(em>>t)&1 and not(oc>>u)&1:
   x=1;w=1<<t;z=1<<u
   if not kg and(u>>2==7*(1-sd)):R.append((pa[0],pa[1:]+(u,),cp|w))
   else:df(u,em^w,oc^w^z,pa+(u,),cp|w,kg,JM,sd,R)
 if not x and cp:R.append((pa[0],pa[1:],cp))
def gen(bm,bk,wm,wk,sd):
 U,V,E,F,JM=(bm,bk,wm,wk,JB)if sd==0 else(wm,wk,bm,bk,JW)
 O=U|V|E|F;EM=E|F;R=[];p=U|V
 while p:
  q=p&-p;s=L(q);p^=q
  df(s,EM,O^(1<<s),(s,),0,(V>>s)&1,JM,sd,R)
 if R:return R
 p=U|V
 while p:
  q=p&-p;s=L(q);p^=q
  T=SK[s] if(V>>s)&1 else(SB[s] if sd==0 else SW[s])
  for t in T:
   if not(O>>t)&1:R.append((s,(t,),0))
 return R
def mk(bm,bk,wm,wk,sd,m):
 s,e,cp=m[0],m[1][-1],m[2]
 A,B,C,D=(bm,bk,wm,wk)if sd==0 else(wm,wk,bm,bk)
 if(A>>s)&1:
  A^=1<<s
  if e>>2==7*(1-sd):B|=1<<e
  else:A|=1<<e
 else:B^=(1<<s)|(1<<e)
 C&=~cp;D&=~cp
 return(A,B,C,D)if sd==0 else(C,D,A,B)
def ev(bm,bk,wm,wk,sd):
 n=(bm|bk|wm|wk).bit_count()
 m=100*(bm.bit_count()-wm.bit_count())+KV*(bk.bit_count()-wk.bit_count())
 v=m+m*(24-n)//96
 for B,T,g in((bm,PM,1),(bk,PK,1),(wm,PM,-1),(wk,PK,-1)):
  x=B
  while x:
   q=x&-x;v+=g*T[L(q) if g>0 else 31-L(q)];x^=q
 return v if sd==0 else -v
class A(Exception):pass
N=0;TT={}
def sr(bm,bk,wm,wk,sd,d,a,b,pl,nc,tp):
 global N
 N+=1
 if N>BG:raise A
 if nc>=40:return 0
 k=(bm,bk,wm,wk,sd);e=TT.get(k)
 if e and e[0]>=d and(e[1]==1 or(e[1]==2 and e[2]>=b)or(e[1]==3 and e[2]<=a)):return e[2]
 mv=gen(bm,bk,wm,wk,sd)
 if not mv:return -M+pl
 if tp+pl>=400:return 0
 cp=[m for m in mv if m[2]]
 if d<=0:
  if not cp:return ev(bm,bk,wm,wk,sd)
  mv=cp
 EK=wk if sd==0 else bk
 def os(m):
  v=0;c=m[2]
  while c:
   q=c&-c;v+=300 if(EK>>L(q))&1 else 100;c^=q
  if e and m==e[3]:v+=10000
  if m[1][-1]>>2==7*(1-sd) and((bm if sd==0 else wm)>>m[0])&1:v+=50
  return v
 mv.sort(key=os,reverse=True)
 a0=a;bv=-10**9;bs=None
 for m in mv:
  nb=mk(bm,bk,wm,wk,sd,m)
  v=-sr(nb[0],nb[1],nb[2],nb[3],1-sd,d-1,-b,-a,pl+1,0 if m[2] else nc+1,tp)
  if v>bv:bv=v;bs=m
  if v>a:a=v
  if a>=b:break
 if abs(bv)<M-500:TT[k]=(d,2 if bv>=b else 3 if bv<=a0 else 1,bv,bs)
 return bv
def ch(bm,bk,wm,wk,sd,nc,tp,lg):
 global N
 if len(lg)==1:return lg[0]
 if len(TT)>250000:TT.clear()
 N=0;best=lg[0];sc={}
 for d in range(1,40):
  try:
   lg.sort(key=lambda m:sc.get(m,0),reverse=True)
   bb=best;bv=-10**9
   for m in lg:
    nb=mk(bm,bk,wm,wk,sd,m)
    v=-sr(nb[0],nb[1],nb[2],nb[3],1-sd,d-1,-10**9,10**9,1,0 if m[2] else nc+1,tp)
    sc[m]=v
    if v>bv:bv=v;bb=m
   best=bb
   if bv>M-500:break
  except A:break
 return best
def ms(m):
 return ''.join(chr(97+2*(x&3)+(x>>2&1))+str((x>>2)+1) for x in (m[0],)+m[1])
def bd(p):
 b,sd,nc=p.split();P=[0]*4
 for i,ch in enumerate(b):
  if ch!='.':P['bBwW'.index(ch)]|=1<<i
 return P[0],P[1],P[2],P[3],sd=='w',int(nc)
V=os.environ['MAKEFUN_ENV_URL']
def post(p,o):
 return json.loads(W(R(V+p,json.dumps(o).encode(),{'Content-Type':'application/json'})).read())
while 1:
 g=post('/game',{})
 if g.get('status')=='done':break
 n=g['game']
 while g.get('status')=='your_move':
  bm,bk,wm,wk,sd,nc=bd(g['position'])
  lg=gen(bm,bk,wm,wk,sd)
  m=ch(bm,bk,wm,wk,sd,nc,g['plies'],lg)
  r=post('/move',{'game':n,'move':ms(m)})
  if 'error' in r:r=post('/move',{'game':n,'move':g['legal_moves'][0]})
  g=r
 TT.clear()
