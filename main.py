import json,os,urllib.request as q
U=os.environ['MAKEFUN_ENV_URL']
F='abcdefgh'
A=[s//4 for s in range(32)];B=[(s%4)*2+s//4%2 for s in range(32)]
S=[-1]*128;J=[-1]*128
for s in range(32):
 for d in range(4):
  u=1-d//2*2;v=d%2*2-1;r=A[s]+u;f=B[s]+v
  if 0<=r<8 and 0<=f<8:
   S[s*4+d]=r*4+f//2;r+=u;f+=v
   if 0<=r<8 and 0<=f<8:J[s*4+d]=r*4+f//2
NM=[F[B[s]]+str(A[s]+1) for s in range(32)]
DR=[0,(0,1),range(4),0,0,(2,3),range(4)]
VM=tuple(100+6*A[s]+(6 if A[s]==0 else 0)+(2 if 2<=B[s]<=5 else 0) for s in range(32))
VK=tuple(146-abs(2*A[s]-7)//2-abs(2*B[s]-7)//2 for s in range(32))
TT={};N=0;LIM=20000
def cr(p,t):return p%4==1 and(t>=28 if p<3 else t<4)
def ev(b):
 t=0
 for s,p in enumerate(b):
  if p==1:t+=VM[s]
  elif p==2:t+=VK[s]
  elif p==5:t-=VM[31-s]
  elif p==6:t-=VK[31-s]
 return t
def jp(b,s,p,pa,ca,o):
 an=False
 for d in DR[p]:
  l=J[s*4+d]
  if l<0 or b[l]:continue
  m=S[s*4+d];w=b[m]
  if not w or w>>2==p>>2:continue
  an=True;b[m]=0;pa.append(l);ca.append(m)
  if cr(p,l):o.append((tuple(pa),tuple(ca)))
  else:jp(b,l,p,pa,ca,o)
  ca.pop();pa.pop();b[m]=w
 if not an and ca:o.append((tuple(pa),tuple(ca)))
def gen(b,us):
 o=[];t=[]
 for s in range(32):
  p=b[s]
  if p and p>>2==us:
   pa=[s];ca=[];b[s]=0;jp(b,s,p,pa,ca,o);b[s]=p
   if not o:
    for d in DR[p]:
     x=S[s*4+d]
     if x>=0 and not b[x]:t.append(((s,x),()))
 return o or t
def mk(b,m):
 f=m[0][0];t=m[0][-1];p=b[f];b[f]=0;tk=[]
 for c in m[1]:tk.append(b[c]);b[c]=0
 b[t]=p+1 if cr(p,t) else p
 return(p,tk)
def un(b,m,u):
 p,tk=u;f=m[0][0];t=m[0][-1];b[t]=0;b[f]=p
 for c,v in zip(m[1],tk):b[c]=v
def order(ms,b,us):
 t=TT.get((bytes(b),us))
 ms.sort(key=lambda m:(100000 if t and t[3]==m else 0)+sum(140 if b[c]%4==2 else 100 for c in m[1]),reverse=True)
def sr(b,us,d,a,be,pl,q):
 global N
 N+=1
 if N>LIM:raise TimeoutError
 if q>=40:return 0
 if d<=0:return qs(b,us,a,be,pl,q)
 k=(bytes(b),us);e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  else:be=min(be,e[1])
  if a>=be:return e[1]
 ms=gen(b,us)
 if not ms:return -100000+pl
 order(ms,b,us)
 bv=-1e9;bm=None;fl=0
 for m in ms:
  u=mk(b,m);q2=0 if m[1] else q+1
  v=0 if q2>=40 else -sr(b,1-us,d-1,-be,-a,pl+1,q2)
  un(b,m,u)
  if v>bv:bv=v;bm=m
  if v>a:a=v
  if a>=be:fl=1;break
 TT[k]=(d,bv,fl,bm)
 return bv
def qs(b,us,a,be,pl,q):
 global N
 N+=1
 if N>LIM:raise TimeoutError
 if q>=40:return 0
 ms=gen(b,us)
 if not ms:return -100000+pl
 cs=[m for m in ms if m[1]]
 if not cs:
  s=ev(b);return s if not us else -s
 order(cs,b,us)
 bv=-1e9
 for m in cs:
  u=mk(b,m)
  v=-qs(b,1-us,-be,-a,pl+1,0)
  un(b,m,u)
  if v>bv:bv=v
  if v>a:a=v
  if a>=be:break
 return bv
def rt(b,us,ms,d,q):
 order(ms,b,us)
 bv=-1e9;bm=ms[0]
 for m in ms:
  u=mk(b,m);q2=0 if m[1] else q+1
  v=0 if q2>=40 else -sr(b,1-us,d-1,-1e9,-bv,1,q2)
  un(b,m,u)
  if v>bv:bv=v;bm=m
 return bv,bm
def pm(mv):
 pa=tuple((int(mv[i+1])-1)*4+(ord(mv[i])-97)//2 for i in range(0,len(mv),2))
 return(pa,tuple((pa[i]+pa[i+1])//2 for i in range(len(pa)-1) if abs(pa[i+1]-pa[i])>5))
def choose(b,us,legal,q):
 global N
 if len(legal)==1:return legal[0]
 ms=[pm(m) for m in legal]
 best=ms[0];N=0;TT.clear()
 for d in range(1,11):
  try:v,bm=rt(b,us,ms,d,q)
  except TimeoutError:break
  best=bm
  if abs(v)>90000:break
 return ''.join(NM[s] for s in best[0])
def post(p,body):
 r=q.Request(U+p,data=json.dumps(body).encode(),headers={'content-type':'application/json'})
 try:
  with q.urlopen(r) as x:return json.load(x)
 except Exception:return{'status':'error'}
while True:
 g=post('/game',{})
 if g['status']=='done':break
 while g['status']=='your_move':
  f=g['position'].split();b=bytearray(32)
  for i,ch in enumerate(f[0]):b[i]='.bB..wW'.index(ch)
  us=0 if f[1]=='b' else 1
  mv=choose(b,us,g['legal_moves'],int(f[2]))
  g2=post('/move',{'game':g['game'],'move':mv})
  if g2['status']=='error':
   g2=post('/move',{'game':g['game'],'move':g['legal_moves'][0]})
  g=g2
 print(g['game'],g['outcome'],g['reason'])
print('done',g['wins'],g['draws'],g['losses'])
