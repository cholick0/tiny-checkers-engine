import json as j,os,urllib.request as r
M=1e5;K=250;X=StopIteration
A=[s>>2 for s in range(32)];B=[(s&3)*2+(s//4)%2 for s in range(32)]
J=[[(-1,-1)]*4 for _ in range(32)]
for s in range(32):
 u,v=A[s],B[s]
 for d in range(4):
  a=(d&~1)-1;b=d%2*2-1;x,y=u+2*a,v+2*b
  if 0<=u+a<8 and 0<=v+b<8:J[s][d]=((x*4+(y-x%2)//2)if 0<=x<8 and 0<=y<8 else-1,(u+a)*4+(v+b-(u+a)%2)//2)
W=[15<<28,15]
N=[[0,0,2,4,7,11,16,0][A[s]]+(3 if 2<=A[s]<=5 and 2<=B[s]<=5 else 0)-(B[s]in(0,7))+(8*(A[s]==0 and B[s]>0))for s in range(32)]
G=[3*(min(B[s],7-B[s])+min(A[s],7-A[s]))-6 for s in range(32)]
Y=((2,3),(0,1),range(4))
def V(b,w,k):
 m=p=0;z=b|w
 while z:
  l=z&-z;z^=l;q=l.bit_length()-1
  if b&l:m+=K if k&l else 100;p+=G[q]if k&l else N[q]
  else:m-=K if k&l else 100;p-=G[31-q]if k&l else N[31-q]
 return m,p
def C(b,w,k,s):
 u=w if s else b;t=b if s else w;o=b|w;z=u
 while z:
  l=z&-z;z^=l;q=l.bit_length()-1
  for d in Y[2 if k&l else s]:
   a,n=J[q][d]
   if a>=0 and not(o>>a)&1 and(t>>n)&1:return 1
 return 0
def P(s,t,q,k,d,o,e,T,v,h):
 a=0
 for x in d:
  y,n=J[q][x]
  if y<0 or(o>>y)&1 or not(e>>n)&1:continue
  a=1;z=T|1<<n
  if not k and(W[s]>>y)&1:v.append((t,y,z,1,h*32+y))
  else:P(s,t,y,k,d,o&~(1<<n),e&~(1<<n),z,v,h*32+y)
 if not a and T:v.append((t,q,T,0,h))
def g(b,w,k,s):
 u=w if s else b;t=b if s else w;o=b|w;v=[];z=u
 while z:
  l=z&-z;z^=l;q=l.bit_length()-1;P(s,q,q,k&l,Y[2 if k&l else s],o&~l,t,0,v,32+q)
 if v:return v
 z=u
 while z:
  l=z&-z;z^=l;q=l.bit_length()-1
  for d in Y[2 if k&l else s]:
   y=J[q][d][1]
   if y>=0 and not(o>>y)&1:v.append((q,y,0,not(k&l)and(W[s]>>y)&1,(32+q)*32+y))
 return v
def a(b,w,k,s,m,mt,ps):
 f,t,cp,cr,_=m;wk=k>>f&1;d=-1 if s else 1
 b2=b&~cp if s else b^1<<f|1<<t;w2=w^1<<f|1<<t if s else w&~cp
 x=31-t if s else t;y=31-f if s else f
 if wk:ps+=d*(G[x]-G[y])
 else:
  ps+=d*((G[x]if cr else N[x])-N[y])
  if cr:mt+=d*150
 c=cp
 while c:
  l=c&-c;c^=l;q=l.bit_length()-1;z=q if s else 31-q
  if k&l:mt+=d*K;ps+=d*G[z]
  else:mt+=d*100;ps+=d*N[z]
 k2=k&~cp
 if wk:k2^=1<<f|1<<t
 elif cr:k2|=1<<t
 return b2,w2,k2,mt,ps
T={};L={};H={};Nd=[0,0]
def E(b,w,k,s,q,d,al,be,p,mt,ps):
 Nd[0]+=1
 if Nd[0]>=1e4:raise X
 if q>=40:return 0
 if d<=0 and not C(b,w,k,s):return 0 if Nd[1]+p>=400 else(mt+ps+int(mt*(24-(b|w).bit_count())/96))*(-1 if s else 1)
 v=g(b,w,k,s)
 if not v:return -M+p
 if Nd[1]+p>=400:return 0
 y=(b,w,k,s,q);e=T.get(y);tm=None
 if e and e[0]>=d:
  z=e[1]
  if e[2]==1 or(e[2]==2 and z>=be)or(e[2]==3 and z<=al):return z
  tm=e[3]
 o=[];kl=L.get(p)
 for mv in v:
  f,t,cp,cr,_=mv
  if tm is not None and mv==tm:z=1e6
  elif cp:z=1e5+cp.bit_count()*100+(k&cp).bit_count()*50+(10 if cr else 0)
  elif cr:z=50000
  elif kl and(f,t,cp)==kl:z=60000
  else:z=min(H.get((s,f,t),0),40000)
  o.append((-z,mv))
 o.sort();bt=-M-1;a0=al
 for _,mv in o:
  nb,nw,nk,nm,np=a(b,w,k,s,mv,mt,ps)
  sc=-E(nb,nw,nk,s^1,0 if mv[2]else q+1,d-1,-be,-al,p+1,nm,np)
  if sc>bt:bt=sc;bm=mv
  if sc>al:al=sc
  if al>=be:
   if not mv[2]and not mv[3]:L[p]=(mv[0],mv[1],mv[2]);hk=(s,mv[0],mv[1]);H[hk]=H.get(hk,0)+d*d
   break
 fl=1+(bt>=be)+2*(bt<=a0)
 T[y]=(d,bt,fl,bm);return bt
def R(b,w,k,s,q,gp):
 Nd[1]=gp;mt,ps=V(b,w,k);v=g(b,w,k,s)
 if len(v)==1:return v[0]
 o=list(v);bt=o[0]
 for d in range(1,17):
  Nd[0]=0;al=-M-1;sc=[]
  try:
   for i,mv in enumerate(o):
    nb,nw,nk,nm,np=a(b,w,k,s,mv,mt,ps)
    z=-E(nb,nw,nk,s^1,0 if mv[2]else q+1,d-1,-M-1,-al,1,nm,np);sc.append((-z,i))
    if z>al:al=z
  except X:break
  sc.sort();o=[o[i] for _,i in sc];bt=o[0]
  if sc[0][0]<=200-M:break
 return bt
def Q(pos):
 b=w=k=0
 for i,ch in enumerate(pos[:32]):
  o='bBwW'.find(ch)
  if o+1:
   v=1<<i;b|=v*(o<2);w|=v*(o>1)
   if o%2:k|=v
 return b,w,k,0 if pos[33]=='b'else 1,int(pos[35:])
def post(p,bo):
 q=r.Request(os.environ["MAKEFUN_ENV_URL"]+p,j.dumps(bo).encode())
 with r.urlopen(q)as y:return j.load(y)
while 1:
 d=post("/game",{})
 if d["status"]<"e":break
 while d["status"][0]>"o":
  b,w,k,s,q=Q(d["position"]);mv=R(b,w,k,s,q,d["plies"]);m="";h=mv[4]
  while h>1:x=h&31;m=chr(97+B[x])+str(A[x]+1)+m;h>>=5
  d=post("/move",{"game":d["game"],"move":m})
