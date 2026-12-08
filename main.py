import json,os,urllib.request
U=os.environ["MAKEFUN_ENV_URL"]or exit()
ST=[-1]*512
for i in range(32):
 r,f=i>>2,(i&3)*2+(i>>2&1)
 for d,(dr,df) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  if 0<=r+dr<8 and 0<=f+df<8:ST[i*4+d]=(r+dr)*4+((f+df)>>1)
  if 0<=r+2*dr<8 and 0<=f+2*df<8:ST[i*4+d+128]=(r+2*dr)*4+((f+2*df)>>1)
KP=(-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,0,-6)
P1=[0,0,2,4,7,11,16,0]
def ps(s,K):
 r,f=s>>2,(s&3)*2+(s>>2&1)
 if K:return KP[s]
 v=P1[r]
 if 2<r<6 and 2<f<6:v+=3
 if f in(0,7):v-=1
 if r==0:v+=8*(f in(2,6))+4*(f==4)
 return v
def ev(b,w,k):
 m=p=0
 for s in range(32):
  if b>>s&1:m+=100+(k>>s&1)*50;p+=(KP[s]if k>>s&1 else ps(s,0))
  if w>>s&1:m-=150 if k>>s&1 else 100;p-=(KP[31-s]if k>>s&1 else ps(31-s,0))
 pc=(b|w).bit_count()
 sc=m+p+int(m*(24-pc)/96)
 return sc
def gen(b,w,k,side):
 us,tm=(b,w)if side<1 else(w,b)
 crn=15<<28*(side<1)
 occ=b|w;cap=[]
 lo,hi=side*2,1+side*2
 def rec(s,c,tk,kg,o):
  l2,h2=(0,3)if kg else(lo,hi)
  J=0
  for d in range(l2,h2+1):
   l=ST[c*4+d+128]
   if l>=0 and (o&tm)>>ST[c*4+d]&1 and not o>>l&1:
    J=1;t2=tk|1<<ST[c*4+d]
    if not kg and crn>>l&1:cap.append((s,l,t2,1))
    else:rec(s,l,t2,kg,o&~(1<<ST[c*4+d]))
  if c!=s and not J:cap.append((s,c,tk,0))
 for s in range(32):
  if us>>s&1:
   kg=k>>s&1;l2,h2=(0,3)if kg else(lo,hi)
   for d in range(l2,h2+1):
    l=ST[s*4+d+128]
    if l>=0 and tm>>ST[s*4+d]&1 and not occ>>l&1:rec(s,s,1<<ST[s*4+d],kg,occ^1<<s)
 if cap:return cap
 out=[]
 for s in range(32):
  if us>>s&1:
   kg=k>>s&1;l2,h2=(0,3)if kg else(lo,hi)
   for d in range(l2,h2+1):
    l=ST[s*4+d]
    if l>=0 and not occ>>l&1:out.append((s,l,0,not kg and crn>>l&1))
 return out
def mk(b,w,k,side,f,t,cap,crn):
 us,tm=(b,w)if side<1 else(w,b)
 nk=(k&~cap)&~(1<<f)
 nk|=(1<<t)*(k>>f&1 or crn)
 nf=us^1<<f^1<<t
 return(nf,tm&~cap,nk)if side<1 else(b&~cap,nf,nk)
def nm(b,w,k,side,q,bud,tt,hist,N,dep,al,be):
 N[0]+=1
 if N[0]>bud:return None
 if q>=40:return 0
 mvs=gen(b,w,k,side)
 if not mvs:return-1e5
 if dep<=0 and not mvs[0][2]:return ev(b,w,k)*(1-2*side)
 key=b,w,k,side,q
 t=tt.get(key)
 if t and t[1]>=dep and(t[3]==0 or(t[3]==1 and t[0]>=be)or t[3]==2 and t[0]<=al):return t[0]
 bmv0=t and t[2]
 mvs.sort(key=lambda m:1e9 if bmv0 and m==bmv0 else(m[2].bit_count()+(m[2]&k).bit_count())*20+m[3]*8+hist.get((side,m[0],m[1]),0),reverse=1)
 best,bm=-1e5,mvs[0]
 for m in mvs:
  nb,nw,nk=mk(b,w,k,side,*m)
  r=nm(nb,nw,nk,side^1,not m[2]and q+1,bud,tt,hist,N,dep-1,-be,-al)
  if r is None:return None
  s=-r
  if s>best:best,bm=s,m
  if s>al:al=s
  if al>=be:
   if not m[2]or m[3]:hist[(side,m[0],m[1])]=hist.get((side,m[0],m[1]),0)+dep*dep
   tt[key]=best,dep,bm,1
   break
 else:tt[key]=best,dep,bm,2*(best<al)
 return best
def think(b,w,k,side,q,bud):
 mvs=gen(b,w,k,side)or[None]
 if len(mvs)<2:return mvs[0]
 tt,hist,N={},{},[0]
 best=mvs[0]
 for d in range(1,13):
  r=nm(b,w,k,side,q,bud,tt,hist,N,d,-100001,100001)
  if r is None:break
  if(e:=tt.get((b,w,k,side,q))):best=e[2]
 return best
SQ={}
for r in range(8):
 for i in range(8):SQ[chr(97+i)+str(r+1)]=r*4+(i>>1)
def parse(pos,legal):
 bd,sc,q=pos.split()
 b=w=k=0
 for i,ch in enumerate(bd):
  m=1<<i
  if ch in"bB":b|=m
  elif ch in"wW":w|=m
  if ch in"BW":k|=m
 side=sc=="w"
 bud=20000 if(b|w).bit_count()<11 else 10000
 best=think(b,w,k,side,int(q),bud)or gen(b,w,k,side)or(0,0,0,0)
 for mv in legal:
  sp=[mv[2*i:2*i+2]for i in range(len(mv)//2)]
  f,t=SQ[sp[0]],SQ[sp[-1]];cm=0
  for a,b in zip(sp[:-1],sp[1:]):cm|=1<<((((ord(a[1])+ord(b[1]))>>1)-49)*4+((ord(a[0])+ord(b[0])-194)>>1>>1))
  if f==best[0]and t==best[1]and(not best[2]or cm==best[2]):return mv
 return legal[0]
def main():
 def post(p,d):
  rq=urllib.request.Request(U+p,data=json.dumps(d).encode(),headers={"content-type":"application/json"})
  try:return json.load(urllib.request.urlopen(rq))
  except Exception:exit()
 while True:
  g=post("/game",{})
  if g.get("status")=="done":break
  while g.get("status")=="your_move":g=post("/move",{"game":g["game"],"move":parse(g["position"],g.get("legal_moves")or[])})
if __name__=="__main__":main()
