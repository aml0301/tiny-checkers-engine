import json,os,sys,urllib.request as W
U=os.getenv("MAKEFUN_ENV_URL")or sys.exit()
Q=range(32)
R=[i//4 for i in Q]
C=[i%4*2+i//4%2 for i in Q]
def ix(r,c):return r*4+c//2 if 0<=r<8 and 0<=c<8 and(r+c)%2<1 else-1
D=[(1,-1),(1,1),(-1,-1),(-1,1)]
S=[[ix(R[i]+a,C[i]+b)for a,b in D]for i in Q]
J=[[ix(R[i]+2*a,C[i]+2*b)for a,b in D]for i in Q]
MID={(i,J[i][d]):S[i][d]for i in Q for d in range(4)if J[i][d]>=0}
DR=[0,(0,1),range(4),(2,3),range(4)]
def dfs(b,x,p,ds,h,u,sd):
 e=0
 for d in ds:
  m=S[x][d];l=J[x][d]
  if l|m<0:continue
  q=b[m]
  if not q or q//3==sd or b[l]:continue
  e=1;nb=b[:];nb[x]=0;nb[m]=0;nb[l]=p
  nh=h+[l]
  if(p<2 and R[l]>6)or(p==3 and R[l]<1):u.append(nh)
  else:dfs(nb,l,p,ds,nh,u,sd)
 if not e and len(h)>1:u.append(h)
def caps(b,sd):
 u=[]
 for i,p in enumerate(b):
  if p and p//3==sd:dfs(b,i,p,DR[p],[i],u,sd)
 return u
def quiet(b,sd,o=0):
 u=[]
 for i,p in enumerate(b):
  if p and p//3==sd:
   for d in DR[p]:
    t=S[i][d]
    if t>=0 and not b[t]:
     if o:return 1
     u.append([i,t])
 return u
def apply(b,mv):
 nb=b[:];p=nb[mv[0]];nb[mv[0]]=0;cap=0
 for a,z in zip(mv,mv[1:]):
  if abs(R[a]-R[z])>1:cap=1;nb[MID[a,z]]=0
 last=mv[-1]
 p+=(p<2 and R[last]>6)or(p==3 and R[last]<1)
 nb[last]=p
 return nb,cap
PB=[100+r*6+(1<c<6)*4+(r>5)*14+(r<1)*3 for r,c in zip(R,C)]
PK=[300+(min(c,7-c)+min(r,7-r))*3 for r,c in zip(R,C)]
def ev(b,sd):
 s=0
 for i,p in enumerate(b):
  if p<3:
   if p:s+=PB[i]if p<2 else PK[i]
  else:s-=PB[31-i]if p==3 else PK[i]
 return s if sd<1 else-s
NODES=[0];BUDGET=17000;MATE=10**5
TT={};H={};K=[[0,0]]*64
class Out(Exception):pass
def oscore(b,mv,ttm,ply):
 t=tuple(mv)
 if t==ttm:return 10**6
 v=0
 for a,z in zip(mv,mv[1:]):
  if abs(R[a]-R[z])>1:v+=3000-2000*(b[MID[a,z]]%2)
 p=b[mv[0]]
 if(p<2 and R[mv[-1]]>6)or(p==3 and R[mv[-1]]<1):v+=500
 kk=K[ply]
 if t==kk[0]:v+=9000
 elif t==kk[1]:v+=8000
 return v+H.get((mv[0],mv[-1]),0)
def search(b,sd,dep,al,be,nc,ply):
 NODES[0]+=1
 if NODES[0]>BUDGET:raise Out
 if nc>=40:return 0
 ttm=0;ky=0
 if dep>0:
  ky=(bytes(b),sd,nc);e=TT.get(ky)
  if e:
   ttm=e[3]
   if e[0]>=dep:
    fl=e[2]
    if fl==0:return e[1]
    if fl==1 and e[1]>=be:return e[1]
    if fl==2 and e[1]<=al:return e[1]
 cs=caps(b,sd)
 if dep<=0:
  if not cs:
   if not quiet(b,sd,1):return-MATE+ply
   return ev(b,sd)
  mvs=cs;nd=0
 else:
  mvs=cs if cs else quiet(b,sd)
  if not mvs:return-MATE+ply
  nd=dep-1
 if len(mvs)>1:mvs.sort(key=lambda m:-oscore(b,m,ttm,ply))
 best=-MATE;bm=mvs[0];a0=al;f=1
 for mv in mvs:
  nb,cap=apply(b,mv);nn=(nc+1)*(1-cap)
  if f:sc=-search(nb,1-sd,nd,-be,-al,nn,ply+1)
  else:
   sc=-search(nb,1-sd,nd,-al-1,-al,nn,ply+1)
   if al<sc<be:sc=-search(nb,1-sd,nd,-be,-al,nn,ply+1)
  f=0
  if sc>best:best=sc;bm=mv
  if best>al:al=best
  if al>=be:
   if not cap:
    t=tuple(mv)
    if t!=K[ply][0]:K[ply]=[t,K[ply][0]]
    k=(mv[0],mv[-1]);H[k]=H.get(k,0)+dep*dep
   break
 if dep>0:TT[ky]=(dep,best,(best>=be)+(best<=a0)*2,tuple(bm))
 return best
def parse(ms):return[ix(int(ms[i+1])-1,ord(ms[i])-97)for i in range(0,len(ms),2)]
def choose(pos,legal):
 if len(legal)==1:return legal[0]
 s0,s1,s2=pos.split();sd=s1!="b";nc=int(s2)
 b=list(map(".bBwW".index,s0))
 pairs=[(parse(m),m)for m in legal]
 pairs.sort(key=lambda t:-oscore(b,t[0],0,0))
 best=pairs[0][1];NODES[0]=0;H.clear()
 if len(TT)>2e5:TT.clear()
 K[:]=[[0,0]]*64
 for dep in range(1,13):
  try:
   al=-MATE-1;cur=best;bs=-MATE-1
   for mv,ms in pairs:
    nb,cap=apply(b,mv);sc=-search(nb,1-sd,dep-1,-MATE-1,-al,(nc+1)*(1-cap),1)
    if sc>bs:bs=sc;cur=ms
    if sc>al:al=sc
   best=cur
   pairs.sort(key=lambda t:t[1]!=best)
  except Out:break
 return best
def post(p,o):
 r=W.Request(U+p,json.dumps(o).encode(),{"content-type":"application/json"})
 with W.urlopen(r)as x:return json.load(x)
while True:
 g=post("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  try:mv=choose(g["position"],g["legal_moves"])
  except Exception:mv=g["legal_moves"][0]
  try:g=post("/move",{"game":g["game"],"move":mv})
  except Exception:g=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
