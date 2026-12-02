import json,os,sys,urllib.request,random
U=os.environ.get("MAKEFUN_ENV_URL")or sys.exit("no env")
F="abcdefgh"
R=random.Random(7)
Z=[[R.getrandbits(64)for _ in range(5)]for _ in range(32)]
ZS=R.getrandbits(64)
V=[175,100,0,100,175]
M=[(i//4)*5+(i%4 in(1,2))*2+(i<4)*4 for i in range(32)]
K=[int(4-abs(((i&3)*2+(i//4&1))-3.5))for i in range(32)]
W=[[-1]*4 for _ in range(32)]
J=[[(-1,-1)]*4 for _ in range(32)]
for i in range(32):
 r=i//4;f=(i&3)*2+(r&1)
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  r1,f1=r+a,f+b
  if 0<=r1<8 and 0<=f1<8:
   W[i][d]=r1*4+(f1>>1);r2,f2=r1+a,f1+b
   if 0<=r2<8 and 0<=f2<8:J[i][d]=(W[i][d],r2*4+(f2>>1))
def O(p):return(0,4)if abs(p)==2 else(0,2)if p>0 else(2,4)
def C(b,i,p,th,cp,o):
 d0,d1=O(p)
 m=False
 for d in range(d0,d1):
  q,l=J[i][d]
  if q>=0 and b[q] and(b[q]>0)!=(p>0)and not b[l]:
   if abs(p)==1 and(l>=28 if p>0 else l<4):o.append((th+(l,),cp+(q,)));m=True;continue
   x=b[q];b[q]=0;b[i]=0;b[l]=p
   C(b,l,p,th+(l,),cp+(q,),o)
   b[l]=0;b[q]=x;b[i]=p;m=True
 if not m and cp:o.append((th,cp))
def P(b,s):
 o=[]
 for i,p in enumerate(b):
  if p*s>0:C(b,i,p,(i,),(),o)
 return o
def G(b,s):
 o=P(b,s)
 if o:return o
 for i,p in enumerate(b):
  if p*s>0:
   d0,d1=O(p)
   for d in range(d0,d1):
    l=W[i][d]
    if l>=0 and not b[l]:o.append(((i,l),()))
 return o
def E(b):
 v=0;n=0
 for i,p in enumerate(b):
  if p:n+=1
  if p==1:v+=100+M[i]
  elif p==2:v+=175+K[i]
  elif p==-1:v-=100+M[31-i]
  elif p==-2:v-=175+K[i]
 return v*(48-n)//32
def A(b,m):
 th,cp=m;a=th[0];z=th[-1];p=b[a];b[a]=0;cs=[]
 for c in cp:cs.append(b[c]);b[c]=0
 n=2 if p==1 and z>=28 else-2 if p==-1 and z<4 else p
 b[z]=n
 return a,z,p,n,cs
def D(b,m,u):
 a,z,p,n,cs=u;b[z]=0;b[a]=p
 for c,v in zip(m[1],cs):b[c]=v
def Y(b,m):return sum(V[b[c]+2]for c in m[1])
def H(h,u,m):
 a,z,p,n,cs=u;h^=Z[a][p+2]^Z[z][n+2]^ZS
 for c,v in zip(m[1],cs):h^=Z[c][v+2]
 return h
N=0;MAXN=35000;TT={};KL={};HI={}
X=Exception
def S(b,s,d,a,be,h,pl,c):
 global N;N+=1
 if N>MAXN:raise X
 if c>39:return 0
 if d==0:return Q(b,s,a,be,h,pl,c)
 e=TT.get(h)if c<28 else None;ao=a
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>a:a=e[1]
  elif e[2]==2 and e[1]<be:be=e[1]
  if a>=be:return e[1]
 ms=G(b,s)
 if not ms:return -100000+pl
 tm=e[3]if e else None
 ms.sort(key=lambda m:(m!=tm,m!=KL.get(pl),-Y(b,m)-HI.get(m[0][0]*32+m[0][-1],0)))
 bv=-10**9;bm=None
 for m in ms:
  u=A(b,m);h2=H(h,u,m)
  v=-S(b,-s,d-1,-be,-a,h2,pl+1,(c+1)*(not m[1]))
  D(b,m,u)
  if v>bv:bv=v;bm=m
  if v>a:a=v
  if a>=be:k=m[0][0]*32+m[0][-1];KL[pl]=m;HI[k]=HI.get(k,0)+d*d;break
 if c<28:TT[h]=(d,bv,0 if bv>ao and bv<be else 1 if bv>=be else 2,bm)
 return bv
def Q(b,s,a,be,h,pl,c):
 global N;N+=1
 if N>MAXN:raise X
 if c>39:return 0
 st=E(b)*s
 if st>=be:return be
 if st>a:a=st
 ms=P(b,s)
 if not ms:return a if G(b,s) else-100000+pl
 ms.sort(key=lambda m:-Y(b,m))
 for m in ms:
  u=A(b,m);h2=H(h,u,m)
  v=-Q(b,-s,-be,-a,h2,pl+1,(c+1)*(not m[1]))
  D(b,m,u)
  if v>a:a=v
  if a>=be:return be
 return a
def T(b,s,ms,c):
 global N
 if len(ms)==1:return ms[0]
 N=0;best=ms[0];h=0
 for i,p in enumerate(b):
  if p:h^=Z[i][p+2]
 if s<0:h^=ZS
 try:
  for d in range(1,13):
   bv=-10**9;bb=None
   ms.sort(key=lambda m:m!=best)
   for m in ms:
    u=A(b,m);h2=H(h,u,m)
    v=-S(b,-s,d-1,-10**9,10**9,h2,1,(c+1)*(not m[1]))
    D(b,m,u)
    if v>bv:bv=v;bb=m
   best=bb
 except X:pass
 return best
def post(p,y):
 q=urllib.request.Request(U+p,data=json.dumps(y).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(q)as r:return json.load(r)
 except urllib.error.HTTPError as e:sys.exit(f"{p} {e.code}")
def nm(i):return F[(i&3)*2+(i//4&1)]+str(i//4+1)
MP={'.':0,'b':1,'B':2,'w':-1,'W':-2}
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  t=g["position"].split();b=[MP[c]for c in t[0]];s=1 if t[1]=='b'else-1
  ch=T(b,s,G(b,s),int(t[2]))
  mt="".join(nm(i)for i in ch[0])
  if mt not in g["legal_moves"]:mt=g["legal_moves"][0]
  g=post("/move",{"game":g["game"],"move":mt})
