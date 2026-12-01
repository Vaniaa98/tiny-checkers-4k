import json,os,sys,urllib.request as q
T=[[-1]*4 for _ in range(32)]
A=[0]*32;U=[0]*32;Y=[0]*32;W=[0]*32
D={};L=[[0,0] for _ in range(200)];H=[[0]*1024,[0]*1024];n=[0]
V=[0,0,2,4,7,11,16,0]
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1);v=V[r]
 v+=3 if 2<=r<=5 and 2<=f<=5 else -1 if f in(0,7) else 0
 A[s]=v;U[s]=100+v+(10 if s<4 else 0);Y[s]=130+3*(min(f,7-f)+min(r,7-r))-6
 for d in range(4):
  a=1-d//2*2;b=d%2*2-1;x=r+a;y=f+b
  if 0<=x<8 and 0<=y<8:T[s][d]=(x<<2)|((y-(x&1))>>1)
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1);W[s]=100+A[((7-r)<<2)|((f-((7-r)&1))>>1)]+(10 if s>=28 else 0)
K=(U,Y,W,Y)
def N(s):return 'abcdefgh'[(s&3)*2+(s>>2&1)]+str(s//4+1)
def R(v):
 return ''.join(map(N,v[0]))
def P(t):
 a=t.split();b=[0]*4
 for s,c in enumerate(a[0]):
  d='.bBwW'.find(c)
  if d:b[d-1]|=1<<s
 return tuple(b),0 if a[1]=='b' else 1,int(a[2]) if len(a)>2 else 0
def X(b,v,z):
 p,c,w=v;a=p[0];e=p[-1];n=list(b);o=z*2
 j=o if b[o]>>a&1 else o+1
 n[j]&=~(1<<a);n[o+1 if w and j==o else j]|=1<<e
 q=(1-z)*2;n[q]&=~c;n[q+1]&=~c
 return tuple(n)
def J(b,z,s,k,p,c,o):
 d=range(4) if k else (z*2,z*2+1)
 f=False;v=b[0]|b[1]|b[2]|b[3];w=b[2-2*z]|b[3-2*z]
 for e in d:
  m=T[s][e]
  if m<0 or not w>>m&1:continue
  l=T[m][e]
  if l<0 or v>>l&1:continue
  f=True
  if not k and l//4==7-7*z:o.append((p+(l,),c|(1<<m),True))
  else:J(X(b,((s,l),1<<m,False),z),z,l,k,p+(l,),c|(1<<m),o)
 if not f and len(p)>1:o.append((p,c,False))
def C(b,z):
 o=[]
 for i in (z*2,z*2+1):
  m=b[i]
  while m:
   l=m&-m;q=l.bit_length()-1;m^=l;J(b,z,q,i==z*2+1,(q,),0,o)
 return o
def t(b,z):
 o=[];v=b[0]|b[1]|b[2]|b[3]
 for i in (z*2,z*2+1):
  m=b[i]
  while m:
   l=m&-m;q=l.bit_length()-1;m^=l
   for d in (range(4) if i==z*2+1 else (z*2,z*2+1)):
    s=T[q][d]
    if s>=0 and not v>>s&1:o.append(((q,s),0,i==z*2 and s//4==7-7*z))
 return o
def G(b,z):
 c=C(b,z)
 return c if c else t(b,z)
def E(b,z):
 s=0
 for i,m in enumerate(b):
  v=K[i]
  while m:
   l=m&-m;q=l.bit_length()-1;m^=l;s+=v[q] if i<2 else -v[q]
 return s if z==0 else -s
def O(v,b,z,y):
 p,c,w=v;s=0
 if c:
  k=b[1]|b[3];t=0;m=c
  while m:
   l=m&-m;q=l.bit_length()-1;m^=l;t+=130 if k>>q&1 else 100
  s+=10000+t*10+c.bit_count()*100
 if w:s+=5000
 h=(p[0],p[1])
 if L[y][0]==h:s+=9000
 elif L[y][1]==h:s+=8000
 return -(s+H[z][p[0]*32+p[1]])
def Q(b,z,a,e,y,q):
 n[0]+=1
 if q>=40:return 0
 s=E(b,z)
 if s>=e:return e
 if s>a:a=s
 c=C(b,z)
 if c:
  c.sort(key=lambda m:O(m,b,z,y))
  for m in c:
   v=-Q(X(b,m,z),1-z,-e,-a,y+1,0)
   if v>=e:return e
   if v>a:a=v
  return a
 if not t(b,z):return -100000+y
 return a
def S(b,z,d,a,e,y,q,p):
 n[0]+=1
 if q>=40 or p>=400:return 0
 if d<=0:return Q(b,z,a,e,y,q)
 u=(b,z);g=D.get(u)
 if g and g[0]>=d and (g[1]==0 or g[1]==1 and g[2]>=e or g[1]==2 and g[2]<=a):return g[2]
 v=G(b,z)
 if not v:return -100000+y
 v.sort(key=lambda m:O(m,b,z,y))
 w=-10**9;x=a
 for m in v:
  s=-S(X(b,m,z),1-z,d-1,-e,-x,y+1,0 if m[1] else q+1,p+1)
  if s>w:w=s
  if s>x:
   x=s
   if x>=e:
    if not m[1]:
     k=(m[0][0],m[0][1])
     if L[y][0]!=k:L[y][1]=L[y][0];L[y][0]=k
    H[z][m[0][0]*32+m[0][1]]+=d*d
    break
 f=2 if w<=a else 1 if w>=e else 0
 D[u]=(d,f,w)
 return w
def M(b,z,d,q=0,p=0):
 global L,H
 D.clear();L=[[0,0] for _ in range(200)];H=[[0]*1024,[0]*1024]
 v=G(b,z)
 if not v:return None,0
 if len(v)==1:return v[0],0
 n[0]=0
 v.sort(key=lambda m:O(m,b,z,0))
 w=None;x=-10**9;a=-10**9
 for m in v:
  s=-S(X(b,m,z),1-z,d-1,-10**9,-a,1,0 if m[1] else q+1,p+1)
  if s>x:x=s;w=m
  if s>a:a=s
 return w,n[0]
def Z(u,p,o):
 r=q.Request(u+p,data=json.dumps(o).encode(),headers={'content-type':'application/json'})
 try:
  with q.urlopen(r) as w:return json.load(w)
 except:sys.exit(1)
u=os.environ.get('MAKEFUN_ENV_URL') or sys.exit('MAKEFUN_ENV_URL is not set')
while True:
 g=Z(u,'/game',{})
 if g['status']=='done':break
 while g['status']=='your_move':
  b,z,v=P(g['position'])
  m=M(b,z,10,v,g['plies'])[0]
  s=R(m) if m else 0
  if s not in g['legal_moves']:s=g['legal_moves'][0]
  g=Z(u,'/move',{'game':g['game'],'move':s})
