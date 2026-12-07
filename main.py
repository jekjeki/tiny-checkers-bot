import json,os,urllib.request as u
U=os.environ["MAKEFUN_ENV_URL"]
V=[(1,-1),(1,1),(-1,-1),(-1,1)]
ST=[-1]*128;JU=[-1]*128
for q in range(32):
 r=q//4;f=(q%4)*2+r%2
 for d,(a,b) in enumerate(V):
  x=r+a;y=f+b
  if 0<=x<8 and 0<=y<8:ST[q*4+d]=x*4+y//2
  x+=a;y+=b
  if 0<=x<8 and 0<=y<8:JU[q*4+d]=x*4+y//2
T={};N=0;L=0;A=False;K=[[None,None] for _ in range(128)]
I=10001;M=10000
def D(p):return range(4) if p in(66,87) else range(2) if p==98 else range(2,4)
def C(a,s,p,t,c,o):
 n=False
 for d in D(p):
  l=JU[s*4+d]
  if l<0 or a[l]!=46:continue
  m=ST[s*4+d];v=a[m]
  if v==46 or (v in(98,66))==(p in(98,66)):continue
  n=True;a[m]=46;c.append(m)
  if p in(98,119) and(l>=28 if p==98 else l<4):o.append((t,l,tuple(c),True))
  else:C(a,l,p,t,c,o)
  c.pop();a[m]=v
 if not n and c:o.append((t,s,tuple(c),False))
def G(b,s):
 P=[q for q in range(32) if b[q]!=46 and((s==0 and b[q] in(98,66))or(s==1 and b[q] in(119,87)))]
 o=[]
 for q in P:
  a=bytearray(b);a[q]=46;C(a,q,b[q],q,[],o)
 if o:
  u=[];w=set()
  for m in o:
   k=(m[0],m[1],m[2])
   if k not in w:w.add(k);u.append(m)
  return u
 for q in P:
  p=b[q]
  for d in D(p):
   t=ST[q*4+d]
   if t>=0 and b[t]==46:o.append((q,t,(),p in(98,119) and(t>=28 if p==98 else t<4)))
 return o
def mk(b,m,s):
 a=bytearray(b);p=a[m[0]];a[m[0]]=46
 for c in m[2]:a[c]=46
 a[m[1]]=66 if s==0 and m[3] else 87 if s==1 and m[3] else p
 return bytes(a)
def E(b,s):
 m=0;p=0;t=0
 for q,c in enumerate(b):
  if c==46:continue
  t+=1;r=q//4;f=(q%4)*2+r%2;z=2<=f<=5 and 2<=r<=5
  if c==98:m+=100;p+=r*2+3*z+3*(r==0)
  elif c==66:m+=150;p+=3*z
  elif c==119:m-=100;p-=(7-r)*2+3*z+3*(r==7)
  else:m-=150;p-=3*z
 v=m+p+m*(24-t)//96
 return v if s==0 else -v
def S(b,s,d,al,be,pl,q,gp):
 global N,A
 N+=1
 if A:return 0
 if L and N>=L:A=True;return 0
 if q>=40:return 0
 mv=G(b,s)
 if not mv:return -M+pl
 if gp>=400:return 0
 if d<=0 and not mv[0][2]:return E(b,s)
 k=(b,s,q);e=T.get(k);tm=None
 if e and e[0]>=d:
  sc=e[1]
  if sc>9000:sc-=pl
  elif sc<-9000:sc+=pl
  if e[2]==1:return sc
  if e[2]==2 and sc>=be:return sc
  if e[2]==3 and sc<=al:return sc
  tm=e[3]
 mv.sort(key=lambda m:9999999 if m==tm else 1000000+sum(150 if b[c] in(66,87) else 100 for c in m[2])+50*m[3] if m[2] else 600000 if m in K[pl] else 0,reverse=True)
 best=-I;bm=mv[0];a0=al
 for i,m in enumerate(mv):
  nb=mk(b,m,s);nq=0 if m[2] else q+1
  if i==0:sc=-S(nb,1-s,d-1,-be,-al,pl+1,nq,gp+1)
  else:
   r=1 if d>=3 and i>=3 and not m[2] and not m[3] else 0
   sc=-S(nb,1-s,d-1-r,-al-1,-al,pl+1,nq,gp+1)
   if sc>al:sc=-S(nb,1-s,d-1,-be,-al,pl+1,nq,gp+1)
  if A:return 0
  if sc>best:best=sc;bm=m
  if sc>al:al=sc
  if al>=be:
   if not m[2] and not m[3] and K[pl][0]!=m:K[pl][1]=K[pl][0];K[pl][0]=m
   break
 T[k]=(d,best+pl if best>9000 else best-pl if best<-9000 else best,3 if best<=a0 else 2 if best>=be else 1,bm)
 return best
def H(b,s,legal,q,gp):
 if len(legal)==1:return legal[0]
 ms=[]
 for x in legal:
  R=[];F=[];pa=[]
  for i in range(0,len(x),2):
   f=ord(x[i])-97;r=int(x[i+1])-1;R.append(r);F.append(f);pa.append(r*4+f//2)
  ca=[]
  for j in range(len(pa)-1):
   if abs(R[j]-R[j+1])==2:ca.append((R[j]+R[j+1])//2*4+(F[j]+F[j+1])//2//2)
  ms.append(((pa[0],pa[-1],tuple(ca),b[pa[0]] in(98,119) and(pa[-1]>=28 if s==0 else pa[-1]<4)),x))
 global N,L,A,K
 K=[[None,None] for _ in range(128)]
 best=ms[0]
 for d in range(1,9):
  N=0;L=0 if d==1 else 30000;A=False
  al=-I;sc=[]
  for m,x in ms:
   nb=mk(b,m,s);nq=0 if m[2] else q+1
   v=-S(nb,1-s,d-1,-I,-al,1,nq,gp+1)
   if A:break
   sc.append((v,m,x))
   if v>al:al=v
  if A:break
  sc.sort(key=lambda z:-z[0]);ms=[(m,x) for v,m,x in sc];best=ms[0]
  if sc[0][0]>9000:break
 return best[1]
def post(p,b):return json.load(u.urlopen(u.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})))
while True:
 g=post("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  o=g["position"].split();b=o[0].encode();s=1 if o[1]=="w" else 0
  g=post("/move",{"game":g["game"],"move":H(b,s,g["legal_moves"],int(o[2]),g.get("plies",0))})
