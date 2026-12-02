import json,os,sys,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
def post(p,b):
 r=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with urllib.request.urlopen(r) as x:return json.load(x)
ST=[];MIR=[]
for s in range(32):
 r,k=s//4,s%4;f=2*k+(r&1);row=[]
 for dr,df in((1,1),(1,-1),(-1,1),(-1,-1)):
  r2,f2=r+dr,f+df
  row.append(r2*4+(f2//2) if 0<=r2<8 and 0<=f2<8 else -1)
 ST.append(tuple(row));MIR.append((7-r)*4+((f-((7-r)&1))//2))
PM=[0]*32;PK=[0]*32
for s in range(32):
 r=s//4;f=2*(s%4)+(r&1)
 PM[s]=r*7+10*(r==0)+6*(2<=f<=5)+26*(r==6)
 PK[s]=int(8-abs(f-3.5)-abs(r-3.5))
PS={1:PM,3:[PM[MIR[s]] for s in range(32)],2:PK,4:PK}
DIRS={1:(0,1),3:(2,3),2:(0,1,2,3),4:(0,1,2,3)}
def caps(bd,s,p,path,out):
 for d in DIRS[p]:
  m=ST[s][d]
  if m<0:continue
  l=ST[m][d];q=bd[m]
  if l<0 or bd[l] or not q or (q<3)==(p<3):continue
  bd[m]=0;bd[s]=0
  if (p==1 and l>=28)or(p==3 and l<4):
   bd[l]=p+1;out.append(path+[l]);bd[l]=0
  else:
   bd[l]=p;n=len(out);caps(bd,l,p,path+[l],out)
   if len(out)==n:out.append(path+[l])
   bd[l]=0
  bd[m]=q;bd[s]=p
def moves(bd,black):
 out=[]
 for s in range(32):
  p=bd[s]
  if p and (p<3)==black:caps(bd,s,p,[s],out)
 if out:return out,True
 for s in range(32):
  p=bd[s]
  if p and (p<3)==black:
   for d in DIRS[p]:
    l=ST[s][d]
    if l>=0 and not bd[l]:out.append([s,l])
 return out,False
def mid(a,b):
 for d in range(4):
  m=ST[a][d]
  if m>=0 and ST[m][d]==b:return m
def apply(bd,mv,p):
 nb=bytearray(bd);nb[mv[0]]=0;a=mv[0]
 for b in mv[1:]:
  if abs(a//4-b//4)==2:nb[mid(a,b)]=0
  a=b
 nb[a]=p+1 if (p==1 and a>=28)or(p==3 and a<4) else p
 return nb
def ev(bd,black):
 v=0
 for s in range(32):
  p=bd[s]
  if p==1:v+=100+PM[s]
  elif p==2:v+=290+PK[s]
  elif p==3:v-=100+PM[MIR[s]]
  elif p==4:v-=290+PK[MIR[s]]
 return v if black else -v
TT={};N=[0];CAP=[12000];PL=[0]
class Abort(Exception):pass
def search(bd,black,depth,alpha,beta,ncp,ply,q):
 if ncp>=40:return 0
 mv,iscap=moves(bd,black)
 if not mv:return -100000+ply
 if depth<=0 and (not iscap or q>=8):return ev(bd,black)
 N[0]+=1
 if N[0]>CAP[0]:raise Abort
 key=None;best=None
 if q==0:
  key=(bytes(bd),black)
  ent=TT.get(key)
  if ent and ent[0]>=depth:
   if ent[2]==0:return ent[1]
   if ent[2]==1:alpha=max(alpha,ent[1])
   else:beta=min(beta,ent[1])
   if alpha>=beta:return ent[1]
   best=ent[3]
 if iscap and len(mv)>1:mv.sort(key=lambda m:-bd[mid(m[0],m[1])])
 if not iscap and len(mv)>1:mv.sort(key=lambda m:-(PS[bd[m[0]]][m[1]]-PS[bd[m[0]]][m[0]]))
 if best in mv:mv.remove(best);mv.insert(0,best)
 a0=alpha;val=-10**9
 for m in mv:
  nb=apply(bd,m,bd[m[0]])
  sc=-search(nb,not black,depth-1,-beta,-alpha,0 if iscap else ncp+1,ply+1,q+(depth<=0))
  if sc>val:val=sc;best=m
  if val>alpha:alpha=val
  if alpha>=beta:break
 if q==0 and len(TT)<600000:TT[key]=(depth,val,0 if a0<val<beta else(1 if val>=beta else 2),best)
 return val
def choose(pos):
 parts=pos.split()
 bd=bytearray({".":0,"b":1,"B":2,"w":3,"W":4}[c] for c in parts[0])
 black=parts[1]=="b";ncp=int(parts[2])
 mv,iscap=moves(bd,black)
 if len(mv)==1:return mv[0]
 pieces=sum(1 for x in bd if x)
 base=20000 if PL[0]<=20 else 10000 if PL[0]<=45 else 5000 if PL[0]<=80 else 2500
 CAP[0]=base+base//2 if pieces<=7 else base;N[0]=0
 best=mv[0];depth=2
 while depth<=30:
  depth+=1;val=-10**9;alpha=-10**9;cb=best
  try:
   for m in [best]+[m for m in mv if m!=best]:
    nb=apply(bd,m,bd[m[0]])
    sc=-search(nb,not black,depth-1,-10**9,-alpha,0 if iscap else ncp+1,1,0)
    if sc>val:val=sc;cb=m
    if val>alpha:alpha=val
  except Abort:break
  best=cb
  if N[0]>CAP[0]or val>90000:break
 return best
def name(s):
 r=s//4;return "abcdefgh"[2*(s%4)+(r&1)]+str(r+1)
last=0
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  if g["game"]!=last:last=g["game"];PL[0]=0
  PL[0]+=1
  mv=choose(g["position"])
  ms="".join(name(s) for s in mv)
  if ms not in g["legal_moves"]:ms=g["legal_moves"][0]
  g=post("/move",{"game":g["game"],"move":ms})
