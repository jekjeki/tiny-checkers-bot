import json,os,sys,urllib.request as R
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("MAKEFUN_ENV_URL is not set")
F="abcdefgh"
W=[((i//4),(i%4)*2+(i//4)%2) for i in range(32)]
MP=tuple((r*(r-1)//2+1 if 2<=r<=6 else 0)+(3 if 2<=r<=5 and 2<=f<=5 else 0)-(1 if f in(0,7) else 0)+(8 if r==0 and f in(2,6) else 4 if r==0 and f==4 else 0) for r,f in W)
KP=tuple(3*(min(f,7-f)+min(r,7-r))-6 for r,f in W)
def S(i):
 r,f=W[i];return F[f]+str(r+1)
def I(n):
 r=int(n[1])-1;f=ord(n[0])-97;return r*4+(f-(r&1))//2
def X(r,f):
 return r*4+(f-(r&1))//2 if 0<=r<8 and 0<=f<8 and (r+f)%2==0 else -1
D=((1,-1),(1,1),(-1,-1),(-1,1))
T={};J={}
for i in range(32):
 r,f=W[i]
 for dr,df in D:
  j=X(r+dr,f+df)
  if j>=0:T.setdefault(i,[]).append((j,dr,df))
  m=X(r+dr,f+df);l=X(r+2*dr,f+2*df)
  if m>=0 and l>=0:J.setdefault(i,[]).append((m,l,dr,df))
B=30000;N=[0];TT={};KL={};HI={}
class O(Exception):pass
def P(s):
 return bytes({".":0,"b":1,"B":2,"w":3,"W":4}[c] for c in s.split()[0])
def A(b,m):
 n=bytearray(b);v=n[m[0]];n[m[0]]=0
 for a,c in zip(m,m[1:]):
  ra,rc=W[a][0],W[c][0]
  if abs(rc-ra)==2:n[X((ra+rc)//2,(W[a][1]+W[c][1])//2)]=0
 l=m[-1];rl=W[l][0]
 if v==1 and rl==7:v=2
 if v==3 and rl==0:v=4
 n[l]=v;return bytes(n)
def C(b,i,s,p,o):
 v=b[i];d=((1,-1),(1,1)) if v==1 else ((-1,-1),(-1,1)) if v==3 else D
 e=(3,4) if s==1 else (1,2);f=False
 for m,l,dr,df in J.get(i,()):
  if (dr,df) not in d:continue
  if b[m] in e and b[l]==0:
   f=True;n=bytearray(b);n[l]=n[i];n[i]=0;n[m]=0;rl=W[l][0]
   if (v==1 and rl==7) or (v==3 and rl==0):o.append(p+(l,))
   else:C(bytes(n),l,s,p+(l,),o)
 if not f and len(p)>1:o.append(p)
def G(b,s):
 c=[];o=(1,2) if s==1 else (3,4)
 for i,v in enumerate(b):
  if v in o:C(b,i,s,(i,),c)
 if c:return c
 q=[]
 for i,v in enumerate(b):
  if v not in o:continue
  d=((1,-1),(1,1)) if v==1 else ((-1,-1),(-1,1)) if v==3 else D
  for j,dr,df in T.get(i,()):
   if (dr,df) in d and b[j]==0:q.append((i,j))
 return q
def V(b):
 m=0;p=0;t=0
 for i,v in enumerate(b):
  if not v:continue
  t+=1
  if v==1:m+=100;p+=MP[i]
  elif v==2:m+=150;p+=KP[i]
  elif v==3:m-=100;p-=MP[31-i]
  else:m-=150;p-=KP[31-i]
 return m+p+m*(24-t)//96
def Q(b,s,a,be,q):
 N[0]+=1
 if N[0]>B:raise O
 t=s*V(b)
 if t>=be:return be
 if t>a:a=t
 if q<=0:return a
 m=G(b,s)
 if not m:return -99999
 if abs(W[m[0][0]][0]-W[m[0][1]][0])!=2:return a
 for x in m:
  v=-Q(A(b,x),-s,-be,-a,q-1)
  if v>=be:return be
  if v>a:a=v
 return a
def H(b,s,d,a,be,y):
 N[0]+=1
 if N[0]>B:raise O
 k=(b,s);e=TT.get(k);b0=be
 if e and e[0]>=d:
  _,c,f,z=e
  if f==0:return c
  if f==1 and c>a:a=c
  if f==2 and c<be:be=c
  if a>=be:return c
 m=G(b,s)
 if not m:return -100000+y
 if d<=0:return Q(b,s,a,be,8)
 o=[]
 for x in m:
  v=0
  if abs(W[x[0]][0]-W[x[1]][0])==2:
   q=X((W[x[0]][0]+W[x[1]][0])//2,(W[x[0]][1]+W[x[1]][1])//2);v=100 if b[q] in (1,3) else 150
  o.append((0 if x==KL.get(y) else 1,-v,-HI.get(x,0),x))
 o.sort()
 if e and e[3]:o.sort(key=lambda t:t[3]!=e[3])
 w=-10**9;z=None;a0=a
 for j,(_,cv,_,x) in enumerate(o):
  dd=d-2 if j>=3 and d>=3 and cv==0 else d-1
  if j==0:v=-H(A(b,x),-s,dd,-be,-a,y+1)
  else:
   v=-H(A(b,x),-s,dd,-a-1,-a,y+1)
   if a<v<be:v=-H(A(b,x),-s,d-1,-be,-a,y+1)
  if v>w:w=v;z=x
  if v>a:a=v
  if a>=be:KL[y]=x;HI[x]=HI.get(x,0)+d*d;break
 f=0
 if w<=a0:f=2
 elif w>=b0:f=1
 if len(TT)<30000:TT[k]=(d,w,f,z)
 return w
def K(p,l):
 b=P(p);s=1 if p.split()[1]=="b" else -1
 L=[tuple(I(m[i:i+2]) for i in range(0,len(m),2)) for m in l]
 if len(L)==1:return l[0]
 r=L[0]
 for d in range(1,9):
  N[0]=0
  try:
   v=-10**9;z=None;a=-10**9
   for m in L:
    w=-H(A(b,m),-s,d-1,-10**9,-a,1)
    if w>v:v=w;z=m
    if w>a:a=w
  except O:break
  if z is not None:r=z
 return "".join(S(i) for i in r)
def Z(t,y):
 q=R.Request(U+t,json.dumps(y).encode(),{"content-type":"application/json"})
 try:
  with R.urlopen(q) as r:return json.load(r)
 except Exception as e:sys.exit(e)
while True:
 g=Z("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=Z("/move",{"game":g["game"],"move":K(g["position"],g["legal_moves"])})
