import json,os
from urllib.request import*
U=os.environ["MAKEFUN_ENV_URL"]
P=lambda p,b:json.load(urlopen(Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})))
ST=[];NM=[];MIR=[];PM=[];PK=[]
for s in range(32):
 r,f=s>>2,((s&3)<<1)|(s>>2&1)
 NM.append("abcdefgh"[f]+str(r+1));MIR.append((7-r)*4+(f>>1))
 PM.append((0,2,5,9,14,20,28,0)[r]+(4 if 2<=f<=5 and 2<=r<=5 else 0)+(7 if r==0 else 0)-(3 if r>0 and f in(0,7)else 0))
 PK.append(max(0,9-(abs(2*f-7)+abs(2*r-7))))
 ST.append([r1*4+(f1>>1)if 0<=f1<8 and 0<=r1<8 else -1 for f1,r1 in((f-1,r+1),(f+1,r+1),(f-1,r-1),(f+1,r-1))])
JP=[[((t:=ST[s][d]),((t,ST[t][d])if t>=0 and ST[t][d]>=0 else None))[1]for d in range(4)]for s in range(32)]
def B(x):
 while x:l=x&-x;yield l.bit_length()-1;x^=l
def E(bm,bk,wm,wk):
 s=0
 for b,v in((bm,1),(bk,1),(wm,-1),(wk,-1)):
  for i in B(b):s+=v*(300+PK[i]if b in(bk,wk)else 100+PM[i if v>0 else MIR[i]])
 n=bm.bit_count()+bk.bit_count()+wm.bit_count()+wk.bit_count()
 m=100*(bm.bit_count()-wm.bit_count())+300*(bk.bit_count()-wk.bit_count())
 return s+m*(24-n)//32
def C(pos,king,bm,bk,wm,wk,side,p,out):
 occ=bm|bk|wm|wk;ene=(wm|wk,bm|bk)[side];grew=False
 for d in(range(4)if king else ((0,1),(2,3))[side]):
  j=JP[pos][d]
  if not j:continue
  mid,land=j
  if(ene>>mid)&1 and not(occ>>land)&1:
   b=[bm,bk,wm,wk]
   for k in ((2,3),(0,1))[side]:
    if(b[k]>>mid)&1:b[k]&=~(1<<mid)
   src=side*2+king;b[src]&=~(1<<pos)
   cw=(not king)and((land>>2)==(7,0)[side])
   b[src+cw]|=1<<land;grew=True
   if cw:out.append((p+(land,),tuple(b)))
   else:C(land,king,b[0],b[1],b[2],b[3],side,p+(land,),out)
 if not grew and len(p)>1:out.append((p,(bm,bk,wm,wk)))
def G(bm,bk,wm,wk,side,co=False):
 men,kgs=(bm,bk)if side==0 else(wm,wk);out=[];qm=[];occ=bm|bk|wm|wk
 for pos in B(men|kgs):
  king=(kgs>>pos)&1==1
  C(pos,king,bm,bk,wm,wk,side,(pos,),out)
  if not co:
   src=side*2+king
   for d in(range(4)if king else ((0,1),(2,3))[side]):
    t=ST[pos][d]
    if t>=0 and not(occ>>t)&1:
     b=[bm,bk,wm,wk];b[src]&=~(1<<pos)
     cw=(not king)and((t>>2)==(7,0)[side])
     b[src+cw]|=1<<t
     qm.append(((pos,t),tuple(b)))
 return out if out or co else qm
def I(p):return abs(p[1]-p[0])>6
TT={}
nodes=0;cap=0
class Abort(Exception):pass
def S(bm,bk,wm,wk,side,dp,al,be,ply,nc):
 global nodes
 nodes+=1
 if nodes>=cap:raise Abort()
 if nc>=40:return 0
 ttm=None
 if dp>0:
  key=(bm,bk,wm,wk,side);ent=TT.get(key)
  if ent:
   d0,v0,f0,ttm=ent
   if d0>=dp:
    if f0==0:return v0
    if f0==1:al=max(al,v0)
    else:be=min(be,v0)
    if al>=be:return v0
 mv=G(bm,bk,wm,wk,side,dp<=0)
 if not mv:
  if dp<=0 and G(bm,bk,wm,wk,side):return E(bm,bk,wm,wk)*(1 if side==0 else -1)
  return -100000+ply
 if dp>0:
  def mkey(m):
   p=m[0];s=0
   if p==ttm:s=1<<30
   if I(p):s+=len(p)*10000
   return s
  mv.sort(key=mkey,reverse=True)
 a0=al;best=-1e9;bmp=None
 for p,b in mv:
  v=-S(b[0],b[1],b[2],b[3],1-side,dp-1 if dp>0 else 0,-be,-al,ply+1,0 if I(p)else nc+1)
  if v>best:best=v;bmp=p
  if v>al:al=v
  if al>=be:break
 if dp>0:TT[key]=(dp,best,0 if a0<best<be else(2 if best<=a0 else 1),bmp)
 return best
pool=320000
def choose(pos,legal):
 global cap
 f=pos.split();side=0 if f[1]=="b" else 1;nc=int(f[2]);B4=[0,0,0,0]
 for i,c in enumerate(f[0]):
  if c!=".":B4["bBwW".index(c)]|=1<<i
 bm,bk,wm,wk=B4
 mv=G(bm,bk,wm,wk,side)
 by={"".join(NM[i]for i in p):(p,b)for p,b in mv}
 cand=[(s,)+by[s]for s in legal if s in by]
 if len(cand)<2:return cand[0][0]if cand else legal[0]
 cap=max(4000,min(65000,pool//5))
 best=cand[0]
 try:
  for dp in range(1,64):
   bv=-1e9;bp=None
   for s,p,b in sorted(cand,key=lambda c:c[1]!=best[1]):
    v=-S(b[0],b[1],b[2],b[3],1-side,dp-1,-1e9,1e9,1,0 if I(p)else nc+1)
    if v>bv:bv=v;bp=(s,p,b)
   best=bp
   if nodes>=cap:break
 except Abort:pass
 return best[0]
lg=-1
while 1:
 g=P("/game",{})
 if g["status"]=="done":break
 if g["game"]!=lg:lg=g["game"];pool=320000;TT.clear()
 while g["status"]=="your_move":
  nodes=0;mv=choose(g["position"],g["legal_moves"])
  pool=max(0,pool-nodes)
  g=P("/move",{"game":g["game"],"move":mv})
