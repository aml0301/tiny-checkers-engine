import json,os,sys,urllib.request,urllib.error
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
R=[i//4 for i in range(32)]
C=[(i%4)*2+(i//4)%2 for i in range(32)]
def ix(r,c):
 return r*4+c//2 if 0<=r<8 and 0<=c<8 and (r+c)%2==0 else -1
D=[(1,-1),(1,1),(-1,-1),(-1,1)]
S=[[ix(R[i]+a,C[i]+b) for a,b in D] for i in range(32)]
J=[[ix(R[i]+2*a,C[i]+2*b) for a,b in D] for i in range(32)]
def own(p,sd): return p<=2 if sd==0 else p>=3
def dirs(p): return (0,1) if p==1 else (2,3) if p==3 else (0,1,2,3)
def dfs(b,pos,p,ds,path,out,sd):
 ext=0
 for d in ds:
  m=S[pos][d];l=J[pos][d]
  if l<0 or m<0: continue
  q=b[m]
  if q==0 or own(q,sd) or b[l]!=0: continue
  ext=1;nb=b[:];nb[pos]=0;nb[m]=0;nb[l]=p
  if (p==1 and R[l]==7) or (p==3 and R[l]==0): out.append(path+[l])
  else: dfs(nb,l,p,ds,path+[l],out,sd)
 if not ext and len(path)>1: out.append(path)
def caps(b,sd):
 out=[]
 for i in range(32):
  p=b[i]
  if p and own(p,sd): dfs(b,i,p,dirs(p),[i],out,sd)
 return out
def quiet(b,sd):
 out=[]
 for i in range(32):
  p=b[i]
  if p and own(p,sd):
   for d in dirs(p):
    t=S[i][d]
    if t>=0 and b[t]==0: out.append([i,t])
 return out
def apply(b,mv):
 nb=b[:];p=nb[mv[0]];nb[mv[0]]=0;cap=0
 for k in range(len(mv)-1):
  a,z=mv[k],mv[k+1]
  if abs(R[a]-R[z])==2: cap=1;nb[ix((R[a]+R[z])//2,(C[a]+C[z])//2)]=0
 if p==1 and R[mv[-1]]==7: p=2
 if p==3 and R[mv[-1]]==0: p=4
 nb[mv[-1]]=p
 return nb,cap
def ev(b,sd):
 s=0
 for i in range(32):
  p=b[i]
  if p==0: continue
  r,c=R[i],C[i]
  if p==1: v=100+r*6+(4 if 2<=c<=5 else 0)+(14 if r==6 else 0)+(3 if r==0 else 0)
  elif p==3: v=100+(7-r)*6+(4 if 2<=c<=5 else 0)+(14 if r==1 else 0)+(3 if r==7 else 0)
  else: v=300+(min(c,7-c)+min(r,7-r))*3
  s+=v if p<=2 else -v
 return s if sd==0 else -s
NODES=[0];BUDGET=13000;MATE=100000
class Out(Exception): pass
def okey(b,mv):
 v=0
 for k in range(len(mv)-1):
  a,z=mv[k],mv[k+1]
  if abs(R[a]-R[z])==2:
   q=b[ix((R[a]+R[z])//2,(C[a]+C[z])//2)];v+=300 if q in (2,4) else 100
 p=b[mv[0]]
 if (p==1 and R[mv[-1]]==7) or (p==3 and R[mv[-1]]==0): v+=50
 return -v
def search(b,sd,dep,al,be,nc,ply):
 NODES[0]+=1
 if NODES[0]>BUDGET: raise Out
 if nc>=40: return 0
 cs=caps(b,sd)
 if dep<=0:
  if not cs:
   if not quiet(b,sd): return -MATE+ply
   return ev(b,sd)
  best=-MATE
  for mv in sorted(cs,key=lambda m:okey(b,m)):
   nb,_=apply(b,mv);sc=-search(nb,1-sd,0,-be,-al,0,ply+1)
   if sc>best: best=sc
   if best>al: al=best
   if al>=be: break
  return best
 mvs=cs if cs else quiet(b,sd)
 if not mvs: return -MATE+ply
 best=-MATE
 for mv in sorted(mvs,key=lambda m:okey(b,m)):
  nb,cap=apply(b,mv);sc=-search(nb,1-sd,dep-1,-be,-al,0 if cap else nc+1,ply+1)
  if sc>best: best=sc
  if best>al: al=best
  if al>=be: break
 return best
def parse(ms): return [ix(int(ms[i+1])-1,F.index(ms[i])) for i in range(0,len(ms),2)]
def choose(pos,legal):
 if len(legal)==1: return legal[0]
 pt=pos.split();sd=0 if pt[1]=="b" else 1;nc=int(pt[2])
 mp={".":0,"b":1,"B":2,"w":3,"W":4};b=[mp[ch] for ch in pt[0]]
 pairs=sorted(((parse(m),m) for m in legal),key=lambda t:okey(b,t[0]))
 best=legal[0];NODES[0]=0
 for dep in range(1,13):
  try:
   al=-MATE-1;cur=best;bs=-MATE-1
   for mv,ms in pairs:
    nb,cap=apply(b,mv);sc=-search(nb,1-sd,dep-1,-MATE-1,-al,0 if cap else nc+1,1)
    if sc>bs: bs=sc;cur=ms
    if sc>al: al=sc
   best=cur
   pairs=sorted(pairs,key=lambda t:0 if t[1]==best else 1)
  except Out: break
 return best
def post(p,body):
 req=urllib.request.Request(U+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 with urllib.request.urlopen(req) as r: return json.load(r)
while True:
 g=post("/game",{})
 if g.get("status")=="done": break
 while g.get("status")=="your_move":
  try: mv=choose(g["position"],g["legal_moves"])
  except Exception: mv=g["legal_moves"][0]
  try: g=post("/move",{"game":g["game"],"move":mv})
  except urllib.error.HTTPError: g=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
