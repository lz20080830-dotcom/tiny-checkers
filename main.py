import json,os
from urllib.request import*
U=os.environ["MAKEFUN_ENV_URL"]
P=lambda p,b:json.load(urlopen(Request(U+p,json.dumps(b).encode(),{"content-type":"application/json"})))
A=0xFFFFFFFF;Z=10**9;BC=int.bit_count;Q=100000;E=0xE0E0E0E;F=0xF0F0F0F0;H=0xF0F0F0F;O=0x70707070
NM=[];ST=[]
for s in range(32):
 r,f=s>>2,((s&3)<<1)|(s>>2&1);NM.append("abcdefgh"[f]+str(r+1));ST.append(tuple((r+y)*4+((f+x)>>1)if 8>f+x>=0<=r+y<8 else-1 for x,y in((-1,1),(1,1),(-1,-1),(1,-1))))
UL=lambda x:((x&E)<<3|(x&F)<<4)&A
UR=lambda x:((x&H)<<4|(x&O)<<5)&A
DL=lambda x:(x&F)>>4|(x&E)>>5
DR=lambda x:(x&O)>>3|(x&H)>>4
J=lambda m,g,o,s,e:(DR(o&DR(e))|DL(o&DL(e)))&(m,g)[s]|(UR(o&UR(e))|UL(o&UL(e)))&(g,m)[s]
def gn(b,w,k,s,j=None):
 m,o=((b,w),(w,b))[s];pm=(15<<28,15)[s];R=[];ap=R.append;D=(((0,1),(2,3))[s],range(4))
 if j is None:j=J(m,k&m,o,s,(~(m|o))&A)
 if j:
  def f(q,u,m,o,k,g,sc,pa):
   e=(~(m|o))&A;gr=0
   for d in D[g]:
    t=ST[q][d];x=(1<<t,1<<w2,w2)if t>=0 and(w2:=ST[t][d])>=0 else 0
    if x and(o&x[0])and e&x[1]:
     a,l,n=x;gr=1;M2=m^u|l;O=o^a;r=l&pm>0 and not g;K=k&~u&~a|(l if g or r else 0);sc2=sc+(100,300)[a&k>0]*16
     if r:ap((sc2,pa+(n,),M2,O,K))
     else:f(n,l,M2,O,K,g,sc2,pa+(n,))
   if not gr and len(pa)>1:ap((sc,pa,m,o,k))
  while j:u=j&-j;q=u.bit_length()-1;j^=u;f(q,u,m,o,k,(k>>q)&1,0,(q,))
 else:
  e=(~(b|w))&A;z=m
  while z:
   u=z&-z;p=u.bit_length()-1;z^=u;g=(k>>p)&1
   for d in D[g]:
    if(n:=ST[p][d])>=0 and e>>n&1:
     r=1<<n&pm>0 and not g;pa=(p,n)
     ap((0,pa,m^u|1<<n,o,k&~u|(1<<n if g or r else 0)))
 return[((sc,pa,x,y,z),(sc,pa,y,x,z))[s]for sc,pa,x,y,z in R]
def ev(b,w,k,s):
 bm,bk,wm,wk=b&~k,b&k,w&~k,w&k;t=BC(b|w);kv=155+10*(t<=14)+15*(t<=8)
 m=100*(BC(bm)-BC(wm))+kv*(BC(bk)-BC(wk));v=m+m*(24-t)//48
 for X,Y,g,m1,m2 in((bm,wm,1,15,10),(wm,bm,-1,0xF0000000,0x50000000)):
  if Y:v+=g*(BC(X&m1)*9+15*((X&m2)==m2))
 v+=(BC(bm&0x666600)-BC(wm&0x666600))*8
 return-v if s else v
TT={}
nodes=0;cap=0
class Abort(Exception):pass
def ng(b,w,k,s,d,al,be,pl,nc):
 global nodes;nodes+=1
 if nodes>=cap:raise Abort()
 if nc>=40:return 0
 m,o=((b,w),(w,b))[s];j=J(m,k&m,o,s,e:=(~(m|o))&A)
 if d<1 and not j:return ev(b,w,k,s)if(UL(m)|UR(m)|DL(k&m)|DR(k&m)if s==0 else DL(m)|DR(m)|UL(k&m)|UR(k&m))&e else-Q+pl
 K=(b,w,k,s);tm=None
 if d>0 and(e:=TT.get(K)):
  d0,v0,f0,tm=e
  if d0>=d and(f0==0 or nc<26 and(f0==1 and v0>=be or f0==2 and v0<=al)):return v0
 mv=gn(b,w,k,s,j);hc=j>0
 if not mv:return-Q+pl
 mv.sort(key=lambda x:-x[0]-(1<<30)*(x[1]==tm))
 nd=d-1+(hc and len(mv)==1 and pl<24);n2=0 if hc else nc+1;a0=al;bs=-Z;bp=None
 for ix,(sc,pa,nb,nw,nk)in enumerate(mv):
  p=ix>0 and d>0;rd=p and not hc and d>=3 and ix>=3 and((pa[-1]>>2)not in(0,7)or(k>>pa[0])&1)
  v=-ng(nb,nw,nk,1-s,nd-rd,-al-1,-al,pl+1,n2)if p else-Z
  if v>al or not p:v=-ng(nb,nw,nk,1-s,nd,-be,-al,pl+1,n2)
  if v>bs:bs=v;bp=pa
  if v>al:al=v
  if al>=be:break
 if d>0:TT[K]=(d,bs,(bs<=a0)*2+(bs>=be),bp)
 return bs
PB=(160000,520000,1300000,2100000);TB=(32000,72000,140000,190000);TC=29500000
lg=-1;TN=0
while True:
 g=P("/game",{})
 if g["status"]=="done":break
 if g["game"]!=lg:
  lg=g["game"];TT.clear();r=int(g.get("opponent_rating")or 1285);ti=(r>750)+(r>1150)+(r>1300);pool=PB[ti]
  if g.get("handicap"):pool=max(pool,PB[3])
 pool=min(pool,max(300000,TC-TN-(g["games"]-lg)*700000))
 while g["status"]=="your_move":
  nodes=0;L=g["legal_moves"]
  if len(L)<2:mv=L[0]
  else:
   a,s,n=g["position"].split();b=w=k=0
   for i,z in enumerate(a):b|=(z in"bB")<<i;w|=(z in"wW")<<i;k|=(z in"BW")<<i
   s=s!="b";nc=int(n);mv=gn(b,w,k,s)
   if not mv:mv=L[0]
   else:
    cap=max(3000+1000*(ti>0),min(TB[ti],pool//18));bs=mv[0]
    try:
     for d in range(1,64):
      a2=-Z;bp=None
      for sc,pa,nb,nw,nk in sorted(mv,key=lambda c:c[1]!=bs[1]):
       v=-ng(nb,nw,nk,1-s,d-1,-Z,-a2,1,0 if len(pa)>2 or abs(pa[1]-pa[0])>=7 else nc+1)
       if v>a2:a2=v;bp=(sc,pa,nb,nw,nk)
      if bp:bs=bp
      if nodes>=cap:break
    except Abort:pass
    mv="".join(NM[i]for i in bs[1]);mv=mv if mv in L else L[0]
  pool=max(0,pool-nodes);TN+=nodes;g=P("/move",{"game":g["game"],"move":mv})
