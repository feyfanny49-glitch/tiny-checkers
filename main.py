# Tiny checkers engine for make.fun: alpha-beta with iterative deepening under a
# fixed node cap, a transposition table, killers and a material/advancement eval.
# main.py is the whole engine: Python 3.13 stdlib only, no clock in the search.
import json,os,urllib.request as u
U=os.environ["MAKEFUN_ENV_URL"]
def P(p,b):
 r=u.Request(U+p,json.dumps(b).encode(),{"content-type":"application/json"})
 return json.load(u.urlopen(r))
F="abcdefgh"
def N(i):
 r=i>>2
 return F[(i&3)*2+(r&1)]+str(r+1)
B=[]
for i in range(32):
 r,f=i>>2,(i&3)*2+(i>>2&1)
 a=[]
 for x,y in((1,-1),(1,1),(-1,-1),(-1,1)):
  p,q=r+x,f+y
  a.append(p*4+q//2 if 0<=p<8 and 0<=q<8 else -1)
 B.append(a)
D={1:(0,1),-1:(2,3)}
L={'.':0,'b':1,'B':2,'w':-1,'W':-2}
A=[0,0,2,5,9,15,26,0]
def Y(i):
 r=i>>2
 return 6-abs(7-2*r)//2-abs(7-2*((i&3)*2+(r&1)))//2
def J(b,c,i,p,t,s,o):
 a=0
 for d in (range(4) if p*p==4 else D[c]):
  m=B[i][d]
  if m<0:continue
  q=b[m]
  if q*c>=0:continue
  k=B[m][d]
  if k<0 or b[k]:continue
  a=1
  b[m]=0
  t.append(k);s.append(m)
  if abs(p)==1 and (k>=28 if c>0 else k<4):
   o.append(((tuple(t),tuple(s),1),-1000-len(s)))
  else:
   J(b,c,k,p,t,s,o)
  s.pop();t.pop()
  b[m]=q
 if not a and s:
  o.append(((tuple(t),tuple(s),0),-1000-len(s)))
def G(b,c):
 o=[]
 for i in range(32):
  p=b[i]
  if p*c>0:
   b[i]=0
   J(b,c,i,p,[i],[],o)
   b[i]=p
 if o:
  o.sort(key=lambda x:x[1])
  return [m for m,_ in o]
 for i in range(32):
  p=b[i]
  if p*c>0:
   for d in (range(4) if p*p==4 else D[c]):
    k=B[i][d]
    if k>=0 and b[k]==0:
     z=p==c and (k>=28 if c>0 else k<4)
     o.append((((i,k),(),z),-A[k>>2 if c>0 else (31-k)>>2]-100*z))
 o.sort(key=lambda x:x[1])
 return [m for m,_ in o]
def M(b,m):
 t,s,z=m
 f,e=t[0],t[-1]
 p=b[f]
 v=[b[x] for x in s]
 b[f]=0
 for x in s:b[x]=0
 b[e]=(2 if p>0 else -2) if z else p
 return p,v
def X(b,m,p,v):
 t,s,z=m
 f,e=t[0],t[-1]
 b[e]=0
 b[f]=p
 for x,y in zip(s,v):b[x]=y
def E(b):
 s=0;n=0
 for i,p in enumerate(b):
  if p:
   n+=1
   if p==1:s+=100+A[i>>2]
   elif p==2:s+=160+Y(i)
   elif p==-1:s-=100+A[(31-i)>>2]
   else:s-=160+Y(i)
 if b[0]==1:s+=6
 if b[3]==1:s+=6
 if b[28]==-1:s-=6
 if b[31]==-1:s-=6
 return s+s*(28-n)//16
V=10**6
C=10000
n=0
H={}
K={}
class Cut(Exception):pass
def S(b,c,d,a,w,q):
 global n
 n+=1
 if n>C:raise Cut
 if q>=40:return 0
 h=(tuple(b),c,q)
 e=H.get(h)
 if e is not None:
  if e[0]>=d:
   if e[2]==0:return e[1]
   if e[2]==1 and e[1]<=a:return e[1]
   if e[2]==2 and e[1]>=w:return e[1]
 l=G(b,c)
 if not l:return -V-d
 if d<=0 and not l[0][1]:return E(b)*c
 m=l[0]
 k=K.get(d)
 if not l[0][1] and k in l:
  l.remove(k);l.insert(0,k);m=k
 if e is not None:
  for j,x in enumerate(l):
   if x==e[3]:
    l[0],l[j]=x,l[0]
    m=x
    break
 z=a
 v=-V
 for x in l:
  p,s=M(b,x)
  y=-S(b,-c,d-1,-w,-a,0 if x[1] else q+1)
  X(b,x,p,s)
  if y>v:
   v=y;m=x
  if v>a:a=v
  if a>=w:
   if not x[1]:K[d]=x
   break
 H[h]=(d,v,1 if v<=z else (2 if v>=w else 0),m)
 return v
def Q(b,c,q):
 global n
 l=G(b,c)
 if len(l)==1:return l[0]
 m=l[0]
 n=0
 H.clear();K.clear()
 for d in range(1,40):
  try:
   a=-V
   x=l[0]
   for y in l:
    p,s=M(b,y)
    v=-S(b,-c,d-1,-V,-a,0 if y[1] else q+1)
    X(b,y,p,s)
    if v>a:
     a=v;x=y
   m=x
   l.remove(x);l.insert(0,x)
  except Cut:
   break
 return m
while 1:
 g=P("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  t=g["position"].split()
  b=[L[x] for x in t[0]]
  m=Q(b,1 if t[1]=="b" else -1,int(t[2]))
  s="".join(map(N,m[0]))
  if s not in g["legal_moves"]:s=g["legal_moves"][0]
  g=P("/move",{"game":g["game"],"move":s})
