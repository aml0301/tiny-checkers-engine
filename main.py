import json,os,urllib.request as W
U=os.environ["MAKEFUN_ENV_URL"]
Q=range(32);F=range(4)
R=[i//4 for i in Q]
C=[i%4*2+R[i]%2 for i in Q]
def ix(r,c):return r*4+c//2 if 0<=r<8>c>-1 and~r+c&1 else-1
D=[(1,-1),(1,1),(-1,-1),(-1,1)]
S=[[ix(R[i]+a,C[i]+b)for a,b in D]for i in Q]
J=[[ix(R[i]+2*a,C[i]+2*b)for a,b in D]for i in Q]
def md(a,z):return ix((R[a]+R[z])//2,(C[a]+C[z])//2)
def cr(p,i):return R[i]==7 if p<2 else p==3 and R[i]<1
DR=[0,(0,1),F,(2,3),F]
def dfs(b,x,p,h,u,sd):
 e=0
 for d in DR[p]:
  m=S[x][d];l=J[x][d]
  if l|m<0:continue
  if not b[m]or b[m]//3==sd or b[l]:continue
  e=1;nb=b[:];nb[x]=nb[m]=0;nb[l]=p;nh=h+[l]
  u.append(nh)if cr(p,l)else dfs(nb,l,p,nh,u,sd)
 if not e and len(h)>1:u.append(h)
def caps(b,sd):
 u=[];[dfs(b,i,p,[i],u,sd)for i,p in enumerate(b)if p and p//3==sd];return u
def quiet(b,sd):
 return[[i,t]for i,p in enumerate(b)if p and p//3==sd for d in DR[p]if(t:=S[i][d])>=0 and not b[t]]
def apply(b,mv):
 nb=b[:];p=nb[mv[0]];nb[mv[0]]=cap=0
 for a,z in zip(mv,mv[1:]):
  if abs(a-z)>6:cap=1;nb[md(a,z)]=0
 p+=cr(p,mv[-1]);nb[mv[-1]]=p
 return nb,cap
PB=[100+r*6+(c%6>1)*4+(r>5)*14+(r<1)*3 for r,c in zip(R,C)]
PK=[300+(min(c,7-c)+min(r,7-r))*3 for r,c in zip(R,C)]
def runs(b,i,sd):
 e=4-2*sd
 for d in DR[1+2*sd]:
  if(t:=S[i][d])>=0 and not b[t] and not any((k:=S[i][x])>=0 and b[k]==e and any(S[k][y]==i and J[k][y]>=0 and not b[J[k][y]]for y in F)for x in F):return 1
 return 0
def ev(b,sd):
 s=m0=m1=0
 for i,p in enumerate(b):
  if p:
   if p<3:
    s+=PB[i]if p<2 else PK[i]
    if p<2:
     if R[i]==6:s+=80*runs(b,i,0)
     m0+=any(S[i][d]>=0 and not b[S[i][d]]for d in DR[p])
   else:
    s-=PB[31-i]if p==3 else PK[i]
    if p<4:
     if R[i]==1:s-=80*runs(b,i,1)
     m1+=any(S[i][d]>=0 and not b[S[i][d]]for d in DR[p])
 s+=8*(m0-m1)
 return s*(1-2*sd)
NODES=[0];BUDGET=[14e3];MATE=1e5
TT={};H={};K=[[0,0]]*64
class Out(Exception):...
def oscore(b,mv,ttm,ply):
 t=tuple(mv)
 if t==ttm:return 1e6
 v=0
 for a,z in zip(mv,mv[1:]):
  if abs(a-z)>6:v+=3000-2000*(b[md(a,z)]%2)
 v+=500*cr(b[mv[0]],mv[-1])
 v+=9000*(t==K[ply][0])+8000*(t==K[ply][1])
 return v+H.get((mv[0],mv[-1]),0)
def search(b,sd,dep,al,be,nc,ply):
 NODES[0]+=1
 if NODES[0]>BUDGET[0]:raise Out
 if nc>=40:return 0
 ttm=ky=0
 if dep>0:
  ky=(bytes(b),sd,nc);e=TT.get(ky)
  if e:
   ttm=e[3]
   if e[0]>=dep and(not e[2]or e[2]<2 and e[1]>=be or e[2]>1 and e[1]<=al):return e[1]
 mvs=(cs:=caps(b,sd))or quiet(b,sd)
 if not mvs:return-MATE+ply
 if dep<=0 and not cs:return ev(b,sd)
 nd=max(dep-1,0)
 if len(mvs)>1:mvs.sort(key=lambda m:-oscore(b,m,ttm,ply))
 bv=-MATE;bmove=mvs[0];a0=al;f=1
 for mv in mvs:
  nb,cap=apply(b,mv);nn=(nc+1)*(1-cap)
  sc=-search(nb,1-sd,nd,-be if f else-al-1,-al,nn,ply+1)
  if not f and al<sc<be:sc=-search(nb,1-sd,nd,-be,-al,nn,ply+1)
  f=0
  if sc>bv:bv=sc;bmove=mv
  al=max(al,bv)
  if al>=be:
   if not cap:
    t=tuple(mv)
    if t!=K[ply][0]:K[ply]=[t,K[ply][0]]
    k=(mv[0],mv[-1]);H[k]=H.get(k,0)+dep*dep
   break
 if dep>0:TT[ky]=(dep,bv,(bv>=be)+(bv<=a0)*2,tuple(bmove))
 return bv
def parse(ms):return[ix(int(ms[i+1])-1,ord(ms[i])-97)for i in range(0,len(ms),2)]
def choose(pos,legal):
 if len(legal)==1:return legal[0]
 s0,s1,s2=pos.split();sd=s1!="b";nc=int(s2)
 b=list(map(".bBwW".index,s0))
 BUDGET[0]=14e3+7e3*(b.count(0)>25)
 pairs=[(parse(m),m)for m in legal]
 pairs.sort(key=lambda t:-oscore(b,t[0],0,0))
 best=pairs[0][1];NODES[0]=0;H.clear()
 if len(TT)>2e5:TT.clear()
 K[:]=[[0,0]]*64
 for dep in range(1,13):
  try:
   al=-MATE-1;cur=best
   for mv,ms in pairs:
    nb,cap=apply(b,mv);sc=-search(nb,1-sd,dep-1,-MATE-1,-al,(nc+1)*(1-cap),1)
    if sc>al:al=sc;cur=ms
   best=cur
   pairs.sort(key=lambda t:t[1]!=best)
  except Out:break
 return best
def post(p,o):return json.load(W.urlopen(W.Request(U+p,json.dumps(o).encode(),{"content-type":"application/json"})))
G=lambda m:post("/move",{"game":g["game"],"move":m})
while 1:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  lm=g["legal_moves"]
  try:mv=choose(g["position"],lm)
  except:mv=lm[0]
  try:g=G(mv)
  except:g=G(lm[0])
