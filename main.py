#v44
import json,os,urllib.request
NA,NH,NAB,NGH=[int.from_bytes(bytes([x])*8,"little")for x in(254,127,252,63)]
DM=[[(7,NA),(9,NH)],[(-9,NA),(-7,NH)]];DK=DM[0]+DM[1];CM=[[(14,NAB),(18,NGH)],[(-18,NAB),(-14,NGH)]];CK=CM[0]+CM[1]
def pst(m):return[[0,2,5,9,14,20,27,0][7-i//8 if m else i//8]+(6 if i//8==(7 if m else 0)else 0)for i in range(64)]
PB,PW=pst(0),pst(1)
def sh(x,n):return x<<n if n>0 else x>>-n
def gen(s,P):
 a,e=s*2,(1-s)*2;en=P[e]|P[e+1];occ=sum(P);emp=~occ&(1<<64)-1
 if any(sh(sh(P[a+k]&m,d//2)&en,d//2)&emp for k,ds in((0,CM[s]),(1,CK))for d,m in ds):
  out=[]
  def jump(pos,king,Q,cv,path):
   en2=Q[e]|Q[e+1];occ2=sum(Q);found=0
   for d,m in CK if king else CM[s]:
    mid,land=pos+d//2,pos+d
    if not(1<<pos)&m or not 0<=land<64 or not en2>>mid&1 or occ2>>land&1:continue
    found=1;R=list(Q);val=150 if Q[e+1]>>mid&1 else 100
    R[e+1 if val>100 else e]&=~(1<<mid);R[a+king]&=~(1<<pos)
    crown=not king and(land>=56 if s==0 else land<8);R[a+(king or crown)]|=1<<land
    if crown or not jump(land,king,tuple(R),cv+val,path+(land,)):
     out.append((-(cv+val+(60 if crown else 0)),tuple(R),path+(land,)))
   return found
  for king in(0,1):
   x=P[a+king]
   while x:
    b=x&-x;jump(b.bit_length()-1,king,P,0,(b.bit_length()-1,));x^=b
  return out
 out=[]
 for king,ds in((0,DM[s]),(1,DK)):
  for d,m in ds:
   t=sh(P[a+king]&m,d)&emp
   while t:
    b=t&-t;land=b.bit_length()-1;t^=b;R=list(P);R[a+king]&=~(1<<(land-d))
    crown=not king and(land>=56 if s==0 else land<8);R[a+(king or crown)]|=b
    out.append((-60 if crown else 0,tuple(R),(land-d,land)))
 return out
def ev(s,P,nc):
 v=100*(P[0].bit_count()-P[2].bit_count())+150*(P[1].bit_count()-P[3].bit_count())
 for x,T,sg in((P[0],PB,1),(P[2],PW,-1)):
  while x:
   b=x&-x;v+=sg*T[b.bit_length()-1];x^=b
 v+=(24-sum(x.bit_count()for x in P))*4*(1 if v>60 else-1 if v<-60 else 0)
 r=(v if s==0 else -v)+4;return r-nc*3 if r>80 else r+nc*3 if r<-80 else r
TT={};ND=[0];BUD=[0];H=[[0]*4096,[0]*4096]
class Out(Exception):pass
def search(s,P,nc,dep,al,be,ply):
 ND[0]+=1
 if ND[0]>BUD[0]:raise Out
 if nc>=40:return 0
 hit=TT.get((P,s))
 if hit and hit[0]>=dep and ply:
  if hit[1]==0:return hit[2]
  al,be=(max(al,hit[2]),be)if hit[1]==1 else(al,min(be,hit[2]))
  if al>=be:return hit[2]
 mv=gen(s,P);mv.sort(key=lambda m:m[0]*9999-H[s][m[2][0]*64+m[2][-1]])
 if not mv:return-100000+ply
 if dep<=0 and mv[0][0]>-100:return ev(s,P,nc)
 if hit:
  for k,m in enumerate(mv):
   if m[1]==hit[3]:mv.insert(0,mv.pop(k));break
 best=-10**9;bm=None;a0=al
 for k,(ncv,Q,path)in enumerate(mv):
  nn=0 if ncv<=-100 else nc+1;rd=dep-1-(dep>=3 and k>2 and ncv>-100)
  if k==0:v=-search(1-s,Q,nn,rd,-be,-al,ply+1)
  else:
   v=-search(1-s,Q,nn,rd,-al-1,-al,ply+1)
   if al<v<be:v=-search(1-s,Q,nn,dep-1,-be,-al,ply+1)
  if v>best:best,bm=v,Q
  al=max(al,v)
  if al>=be:
   if ncv>-100:H[s][path[0]*64+path[-1]]+=dep*dep
   break
 TT[P,s]=(dep,0 if a0<best<be else 1 if best>=be else 2,best,bm)
 return best
def choose(pos,rating):
 f=pos.split();s=f[1]=="w";nc=int(f[2]);P=[0]*4
 for i,c in enumerate(f[0]):
  if c in"bBwW":
   r=i//4;P["bBwW".index(c)]|=1<<(r*8+(i%4)*2+r%2)
 P=tuple(P);mv=sorted(gen(s,P));best=mv[0]
 if len(mv)>1:
  pc=sum(x.bit_count()for x in P)
  BUD[0]=[2,4,9,12][(rating>900)+(rating>1150)+(rating>1500)]*999*(1+(pc<=8)+(pc<=5))
  TT.clear();ND[0]=0;H[:]=[[0]*4096,[0]*4096]
  for dep in range(5,24):
   cur=None;bv=al=-10**9
   try:
    for ncv,Q,path in mv:
     v=-search(1-s,Q,0 if ncv<=-100 else nc+1,dep-1,-10**9,-al,1)
     if v>bv:bv,cur=v,(ncv,Q,path)
     al=max(al,v)
   except Out:break
   if cur:best=cur;mv.remove(cur);mv.insert(0,cur)
   if ND[0]>BUD[0]//3:break
 return"".join("abcdefgh"[i%8]+str(i//8+1)for i in best[2])
def post(u,p,b):return json.load(urllib.request.urlopen(u+p,json.dumps(b).encode()))
def main():
 u=os.environ["MAKEFUN_ENV_URL"]
 while 1:
  g=post(u,"/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   g=post(u,"/move",{"game":g["game"],"move":choose(g["position"],g.get("opponent_rating",1200))})
if __name__=="__main__":main()