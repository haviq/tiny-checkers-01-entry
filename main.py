import json,os,urllib.request as U
E=os.environ["MAKEFUN_ENV_URL"]
def post(p,b):
 r=U.Request(E+p,data=json.dumps(b).encode(),headers={"ct":"json"})
 with U.urlopen(r)as x:return json.load(x)
R=[i//4 for i in range(32)]
F=[(i%4)*2+i//4%2 for i in range(32)]
NM=["abcdefgh"[f]+str(r+1)for r,f in zip(R,F)]
ID={n:i for i,n in enumerate(NM)}
D=(1,-1),(1,1),(-1,-1),(-1,1)
def ix(r,f):return r*4+f//2 if 0<=r<8 and 0<=f<8 and(r+f)%2==0 else-1
ST=[[ix(r+a,f+b)for a,b in D]for r,f in zip(R,F)]
JP=[[(ix(r+a,f+b),ix(r+2*a,f+2*b))for a,b in D]for r,f in zip(R,F)]
F0=0,1;F1=2,3;A=0,1,2,3
JB,JW,JK=[[[JP[i][j]for j in fs if JP[i][j][1]>=0]for i in range(32)]for fs in(F0,F1,A)]
QB,QW,QK=[[[ST[i][j]for j in fs if ST[i][j]>=0]for i in range(32)]for fs in(F0,F1,A)]
def parse(s):
 b=s[:32];sd=s[33:34]or"b"
 bm=bk=wm=wk=0
 for i,c in enumerate(b):
  if c=="b":bm|=1<<i
  elif c=="B":bk|=1<<i
  elif c=="w":wm|=1<<i
  elif c=="W":wk|=1<<i
 return bm,bk,wm,wk,sd
def app(bm,bk,wm,wk,sd,mv):
 q=[ID[mv[j:j+2]]for j in range(0,len(mv),2)]
 man=(bm if sd=="b"else wm)>>q[0]&1
 if sd=="b":bm&=~(1<<q[0]);bk&=~(1<<q[0])
 else:wm&=~(1<<q[0]);wk&=~(1<<q[0])
 if len(q)==2 and abs(R[q[1]]-R[q[0]])==1:
  bit=1<<q[1]
  if sd=="b":
   if man:bm|=bit
   else:bk|=bit
  else:
   if man:wm|=bit
   else:wk|=bit
 else:
  for a,c in zip(q,q[1:]):
   m=((R[a]+R[c])//2)*4+((F[a]+F[c])//2)//2
   if m>=0:wm&=~(1<<m);wk&=~(1<<m);bm&=~(1<<m);bk&=~(1<<m)
  bit=1<<q[-1];r=R[q[-1]]
  if sd=="b":
   if man and r<7:bm|=bit
   else:bk|=bit
  else:
   if man and r>0:wm|=bit
   else:wk|=bit
 return bm,bk,wm,wk
def gm(bm,bk,wm,wk,sd):
 if sd=="b":me,k,o,ok=bm,bk,wm,wk;jm,jk=JB,JK;qm,qk=QB,QK
 else:me,k,o,ok=wm,wk,bm,bk;jm,jk=JW,JK;qm,qk=QW,QK
 mine=me|k;occ=bm|bk|wm|wk;caps=[]
 for s in range(32):
  if not mine>>s&1:continue
  kg=k>>s&1;jt=jk if kg else jm
  st=[(s,1<<s,())]
  while st:
   p,se,la=st.pop();ex=0
   for m,t in jt[p]:
    if se>>t&1:continue
    if (o|ok)>>m&1 and not occ>>t&1:
     ex=1;r=R[t];cr=not kg and(r==7 if sd=="b"else r==0)
     if cr:caps.append((s,la+(t,)))
     else:st.append((t,se|1<<t,la+(t,)))
   if not ex and p!=s:caps.append((s,la))
 if caps:return[NM[s]+"".join(NM[x]for x in l)for s,l in sorted(set(caps))]
 mv=[]
 for s in range(32):
  if not mine>>s&1:continue
  kg=k>>s&1;qt=qk if kg else qm
  for t in qt[s]:
   if not occ>>t&1:mv.append(NM[s]+NM[t])
 return mv
MB=[-1,8,4,8,0,0,0,-1,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,15,16,16,16,0,0,0,-1]
KB=[-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,0,-6]
MW=[-x for x in MB[::-1]]
KW=[-x for x in KB[::-1]]
def ev(bm,bk,wm,wk):
 mt=po=0
 for i in range(32):
  if bm>>i&1:mt+=100;po+=MB[i]
  elif bk>>i&1:mt+=130;po+=KB[i]
  elif wm>>i&1:mt-=100;po+=MW[i]
  elif wk>>i&1:mt-=130;po+=KW[i]
 return mt+po+mt*(24-bin(bm|bk|wm|wk).count("1"))//96
NO=[0]
PV={}
TT={}
def ab(bm,bk,wm,wk,sd,d,al,be):
 k=(bm,bk,wm,wk,sd,d)
 v=TT.get(k)
 if v:return v
 NO[0]+=1
 if NO[0]>40000:raise OSError
 mv=gm(bm,bk,wm,wk,sd)
 if not mv:return-100000,None
 if d<=0:
  s=ev(bm,bk,wm,wk);return(1-2*(sd=="b"))*s,None
 o="w"if sd=="b"else"b";bs=-100001;bmv=None
 k2=(bm,bk,wm,wk,sd);pm=PV.get(k2)
 if pm:mv.sort(key=pm.__eq__,reverse=1)
 for m in mv:
  n=app(bm,bk,wm,wk,sd,m);s,_=ab(n[0],n[1],n[2],n[3],o,d-1,-be,-al);s=-s
  if s>bs:
   bs,bmv=s,m
   if s>al:
    al=s
    if al>=be:break
 TT[k]=(bs,bmv)
 PV[k2]=bmv
 return bs,bmv
def ch(bm,bk,wm,wk,sd):
 mv=gm(bm,bk,wm,wk,sd)
 if not mv:return None
 if len(mv)<2:return mv[0]
 mv.sort(key=lambda x:(-len(x),x));bs=mv[0]
 NO[0]=0;TT.clear();PV.clear()
 o="w"if sd=="b"else"b"
 try:
  for d in range(1,13):
   best=-100001;al=-100001
   for m in mv:
    n=app(bm,bk,wm,wk,sd,m);s,_=ab(n[0],n[1],n[2],n[3],o,d-1,-100001,-al);s=-s
    if s>best:
     best,bs=s,m
     if s>al:al=s
 except:pass
 return bs
while 1:
 g=post("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  bm,bk,wm,wk,sd=parse(g["position"])
  for h in g.get("handicap")or[]:
   if h in ID:
    i=1<<ID[h];bm&=~i;bk&=~i
  g=post("/move",{"game":g["game"],"move":ch(bm,bk,wm,wk,sd)})

# e
# p