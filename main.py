import json,os
from urllib.request import Request,urlopen
E=os.environ["MAKEFUN_ENV_URL"]
S=[];J=[];M=[];K=[];A=[0,0,2,4,7,11,16,0];Q=((0,1),(2,3),(0,1,2,3))
for q in range(32):
 r=q//4;f=(q%4)*2+r%2;s=[];j=[]
 for a in(1,-1):
  for b in(-1,1):
   x,y=r+a,f+b
   s.append(x*4+y//2 if 0<=x<8 and 0<=y<8 else -1)
   x,y=r+2*a,f+2*b
   j.append(x*4+y//2 if 0<=x<8 and 0<=y<8 else -1)
 S.append(tuple(s));J.append(tuple(j))
 m=A[r]
 m+=3*(2<=r<=5 and 2<=f<=5)
 m-=f in(0,7)
 if r==0:m+=8*(f%4==2)+4*(f==4)
 M.append(m);K.append(3*(min(f,7-f)+min(r,7-r))-6)
N=[0];D=[0];L=[16000];T={};KL=[0]*256;H=[0]*2048
def I(m):
 while m:l=m&-m;yield l.bit_length()-1;m^=l
def P(p,b):
 r=Request(E+p,data=json.dumps(b).encode())
 try:
  with urlopen(r) as x:return json.load(x)
 except Exception:return None
def C(mv):
 p=[]
 for i in range(0,len(mv),2):
  f=ord(mv[i])-97;r=int(mv[i+1])-1
  p.append(r*4+(f>>1))
 c=0
 for a,b in zip(p,p[1:]):
  if b in J[a]:c|=1<<S[a][J[a].index(b)]
 return p[0],p[-1],c
def G(b,w,k,s):
 u=b if s==0 else w;t=w if s==0 else b;o=b|w;c=[]
 def j(q,g,o,t,a,z):
  n=0
  for d in Q[2 if g else s]:
   l=J[q][d]
   if l<0 or(o>>l)&1:continue
   m=S[q][d]
   if not(t>>m)&1:continue
   n=1;h=a|(1<<m)
   if not g and(l>=28 if s==0 else l<4):c.append((z,l,h))
   else:j(l,g,o&~(1<<m),t&~(1<<m),h,z)
  if not n and a:c.append((z,q,a))
 for q in I(u):j(q,(k>>q)&1,o^(1<<q),t,0,q)
 if c:return c,1
 v=[]
 for q in I(u):
  g=(k>>q)&1
  for d in Q[2 if g else s]:
   y=S[q][d]
   if y>=0 and not(o>>y)&1:v.append((q,y,0))
 return v,0
def V(b,w,k):
 a=0;p=0;n=0
 for q in I(b):
  n+=1
  if(k>>q)&1:a+=135;p+=K[q]
  else:a+=100;p+=M[q]
 for q in I(w):
  n+=1;z=31-q
  if(k>>q)&1:a-=135;p-=K[z]
  else:a-=100;p-=M[z]
 return a+p+a*(24-n)//96
def Y(b,w,k,s,mv):
 f,tt,cc=mv
 if s==0:nb=(b^(1<<f))|(1<<tt);nw=w&~cc
 else:nw=(w^(1<<f))|(1<<tt);nb=b&~cc
 nk=k&~cc&~(1<<f)
 if((k>>f)&1)or(tt>=28 if s==0 else tt<4):nk|=1<<tt
 return nb,nw,nk
def W(z,p):return z-p if z>99900 else z+p if z<-99900 else z
def X(b,w,k,s,q,g,p,d,a,be):
 N[0]+=1
 if N[0]>=L[0]:D[0]=1;return 0
 if q>=40:return 0
 v,c=G(b,w,k,s)
 if not v:return -100000+p
 if g+p>=400:return 0
 if d<=0 and not c:
  e=V(b,w,k)
  return e if s==0 else -e
 if d<0:d=0
 y=b|w<<32|k<<64|s<<96
 e=T.get(y);t=None
 if e and e[0]>=d:
  z=W(e[1],p)
  if e[2]==1 or e[2]==2 and z>=be or e[2]==3 and z<=a:return z
  t=e[3]
 def o(mv):
  f,tt,cc=mv
  if mv==t:return 1<<30
  z=0
  if cc:
   v2=0
   for qq in I(cc):v2+=135 if(k>>qq)&1 else 100
   z=(1<<28)+v2
   if tt>=28 if s==0 else tt<4:z+=50
  elif tt>=28 if s==0 else tt<4:z=1<<27
  elif mv==KL[p*2]:z=1<<26
  elif mv==KL[p*2+1]:z=(1<<26)-1
  else:z=H[s*1024+f*32+tt]
  return z
 v.sort(key=o,reverse=True)
 be2=-100001;bm=v[0];a0=a
 for mv in v:
  nb,nw,nk=Y(b,w,k,s,mv)
  z=-X(nb,nw,nk,s^1,0 if mv[2] else q+1,g,p+1,d-1,-be,-a)
  if D[0]:return 0
  if z>be2:be2=z;bm=mv
  if z>a:a=z
  if a>=be:
   if not mv[2]:
    if KL[p*2]!=mv:KL[p*2+1]=KL[p*2];KL[p*2]=mv
    H[s*1024+mv[0]*32+mv[1]]+=d*d+1
   break
 z=W(be2,p)
 T[y]=(d,z,3 if be2<=a0 else 2 if be2>=be else 1,bm)
 return be2
def R(b,w,k,s,q,g,v):
 if len(v)==1:return v[0]
 N[0]=0;D[0]=0;be=v[0];o=list(v)
 for d in range(1,33):
  a=-100001;sc=[]
  for mv in o:
   nb,nw,nk=Y(b,w,k,s,mv)
   z=-X(nb,nw,nk,s^1,0 if mv[2] else q+1,g,1,d-1,-100001,-a)
   if D[0]:break
   sc.append((z,mv))
   if z>a:a=z
  if D[0] or not sc:break
  sc.sort(key=lambda x:x[0],reverse=True);be=sc[0][1];o=[mv for _,mv in sc]
  if sc[0][0]>=99800:break
 return be
while True:
 g=P("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  sqs,sd,qq=g["position"].split()
  b=w=k=0
  for i,ch in enumerate(sqs):
   if ch in"bB":b|=1<<i
   elif ch in"wW":w|=1<<i
   if ch.isupper():k|=1<<i
  s=0 if sd=="b" else 1
  v=[C(mv) for mv in g["legal_moves"]]
  mv=R(b,w,k,s,int(qq),g["plies"],v)
  txt=g["legal_moves"][0]
  for mv2,c2 in zip(g["legal_moves"],v):
   if c2==mv:txt=mv2;break
  g=P("/move",{"game":g["game"],"move":txt})or P("/move",{"game":g["game"],"move":g["legal_moves"][0]})or P("/game",{})
