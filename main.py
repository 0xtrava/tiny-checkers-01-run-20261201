import json,os,sys,urllib.error,urllib.request
U=os.environ['MAKEFUN_ENV_URL']
F='abcdefgh'
N=[];J=[];MID={};D={'b':1,'B':2,'w':-1,'W':-2,'.':0}
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1);n=[];j=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  a=-1;l=-1;m=-1
  r2=r+dr;f2=f+df
  if 0<=r2<8 and 0<=f2<8:
   a=r2*4+(f2>>1)
   r3=r2+dr;f3=f2+df
   if 0<=r3<8 and 0<=f3<8:
    l=r3*4+(f3>>1);m=a;MID[(s,l)]=m
  n.append(a);j.append((l,m))
 N.append(tuple(n));J.append(tuple(j))
CT=(0,1,3,4,4,3,1,0)
PM=tuple((i>>2)*6+CT[(i&3)*2+((i>>2)&1)] for i in range(32))
PK=tuple((3-abs((i>>2)-3))*2+CT[(i&3)*2+((i>>2)&1)] for i in range(32))
def jumps(b,i,p,s,path):
 o=[]
 for d in range(4):
  if p*p==1 and (d<2)!=(s>0):continue
  l,m=J[i][d]
  if l>=0 and not b[l] and b[m]*s<0:
   v=b[m];b[m]=0;b[i]=0
   q=2*s if p*p==1 and (l>>2)==(7 if s>0 else 0) else p
   b[l]=q
   if q!=p:o.append(path+(l,))
   else:
    r=jumps(b,l,q,s,path+(l,))
    o.extend(r if r else [path+(l,)])
   b[l]=0;b[m]=v;b[i]=p
 return o
def gen(b,s):
 c=[]
 for i,p in enumerate(b):
  if p*s>0:c+=jumps(b,i,p,s,(i,))
 if c:return c
 m=[]
 for i,p in enumerate(b):
  if p*s>0:
   for d in range(4):
    if p*p==1 and (d<2)!=(s>0):continue
    t=N[i][d]
    if t>=0 and not b[t]:m.append((i,t))
 return m
def ev(b):
 v=0
 for i,p in enumerate(b):
  if p==1:v+=100+PM[i]
  elif p==2:v+=200+PK[i]
  elif p==-1:v-=100+PM[31-i]
  elif p==-2:v-=200+PK[i]
  if p*p==4:
   for d in range(4):
    t=N[i][d]
    if t>=0 and not b[t]:v+=5 if p>0 else -5
 return v
def domv(b,m,s):
 p=b[m[0]];b[m[0]]=0;c=[]
 for a,l in zip(m,m[1:]):
  if abs((l>>2)-(a>>2))==2:
   k=MID[(a,l)];c.append((k,b[k]));b[k]=0
 q=2*s if p*p==1 and (m[-1]>>2)==(7 if s>0 else 0) else p
 b[m[-1]]=q
 return p,c
def unmv(b,m,z):
 p,c=z
 b[m[-1]]=0;b[m[0]]=p
 for k,v in c:b[k]=v
T={};K=[0]*64;H=[0]*1024;C=[0,8000]
class A(Exception):pass
def qs(b,s,a,be,pl):
 ms=gen(b,s)
 if not ms:return -10000-pl
 if abs((ms[0][1]>>2)-(ms[0][0]>>2))!=2:return s*ev(b)
 if pl>24:return s*ev(b)
 for m in ms:
  z=domv(b,m,s)
  v=-qs(b,-s,-be,-a,pl+1)
  unmv(b,m,z)
  if v>=be:return v
  if v>a:a=v
 return a
def srch(b,s,d,a,be,pl):
 C[0]+=1
 if C[0]>C[1]:raise A
 if d<=0:return qs(b,s,a,be,pl)
 ms=gen(b,s)
 if not ms:return -10000-pl
 k=(tuple(b),s,d);e=T.get(k);bm=None
 if e:
  sc,fl,_=e
  if fl==0:return sc
  if fl==1:a=max(a,sc)
  else:be=min(be,sc)
  if a>=be:return sc
  bm=e[2]
 ms.sort(key=lambda m:(-(m==bm)*100000-(len(m)-1)*1000-(m==K[pl])*5000-H[m[0]*32+m[-1]]))
 ao=a;best=-99999;bestm=ms[0];fl=2
 for j,m in enumerate(ms):
  z=domv(b,m,s)
  if j:
   v=-srch(b,-s,d-1,-a-1,-a,pl+1)
   if a<v<be:v=-srch(b,-s,d-1,-be,-a,pl+1)
  else:v=-srch(b,-s,d-1,-be,-a,pl+1)
  unmv(b,m,z)
  if v>best:best=v;bestm=m
  if v>a:a=v
  if a>=be:
   fl=1
   if abs((m[1]>>2)-(m[0]>>2))!=2:
    K[pl]=m
    H[m[0]*32+m[-1]]+=d
   break
 if fl==2 and best>ao:fl=0
 T[k]=(best,fl,bestm)
 return best
def think(b,s,legal,plies):
 if len(legal)==1:return legal[0]
 C[0]=0
 if len(T)>300000:T.clear()
 C[1]=8000 if plies<80 else 5000
 best=None
 for d in range(1,13):
  try:
   srch(b,s,d,-10**9,10**9,0)
   e=T.get((tuple(b),s,d))
   if e:best=e[2]
  except A:break
 if best is None:best=gen(b,s)[0]
 mv=''.join(F[(i&3)*2+((i>>2)&1)]+str((i>>2)+1) for i in best)
 return mv if mv in legal else legal[0]
def post(p,y):
 q=urllib.request.Request(U+p,data=json.dumps(y).encode(),headers={'content-type':'application/json'})
 try:
  with urllib.request.urlopen(q) as r:return json.load(r)
 except urllib.error.HTTPError as e:return {'_err':e.code}
 except Exception as e:sys.exit(f'{p}: {e}')
def parse(t):
 w=t.split()
 return [D[c] for c in w[0]],1 if w[1]=='b' else -1
while True:
 g=post('/game',{})
 if '_err' in g:sys.exit('game err')
 if g.get('status')=='done':break
 while g.get('status')=='your_move':
  b,s=parse(g['position'])
  mv=think(b,s,g['legal_moves'],g.get('plies',0))
  h=post('/move',{'game':g['game'],'move':mv})
  if '_err' in h:
   o=g['legal_moves'];h=post('/move',{'game':g['game'],'move':o[1] if o[0]==mv else o[0]})
   if '_err' in h:sys.exit('move refused')
  g=h
