const fs=require('fs');
const[D,V,G,M,X,Q,Y]=['#DIV/0!','#VALUE!','#REF!','#NAME?','#N/A','#NUM!','#CIRC!'].map(c=>({e:c}));
const e=v=>v&&v.e,L=Math.floor;
const N=v=>{if(typeof v!='string')return typeof v=='number'?v:v===null?0:v?1:0;let m=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/.exec(v);if(!m)throw V;return m[2]?+m[1]/100:+m[1]};
const T=v=>v===null?'':typeof v=='string'?v:typeof v=='boolean'?v?'TRUE':'FALSE':''+(+v.toPrecision(15));
const B=v=>typeof v=='string'?{true:1,false:0}[v.toLowerCase()]??(()=>{throw V})():v===null?false:!!v;
const R=t=>t=='number'?0:t=='string'?1:2;
const Z=(x,y)=>x===null?(typeof y=='number'?0:typeof y=='string'?'':!1):x;
const K=(a,b)=>{a=Z(a,b),b=Z(b,a);if(typeof a!==typeof b)return R(typeof a)-R(typeof b);if(typeof a=='string')a=a.toLowerCase(),b=b.toLowerCase();return(a>b)-(a<b)};
const J=x=>{if(!isFinite(x))throw Q;return x};
const D0=-25569*864e5;
let S='',I=0,GS=new Set(),cells={},cyc=new Set(),vals={};
const P={'=':1,'<>':1,'<':1,'>':1,'<=':1,'>=':1,'&':2,'+':3,'-':3,'*':4,'/':4,'^':5};
const F=a=>a.length>1&&(a[0]=='r'||a[0]=='R');
function sk(){while(S[I]==' ')I++}
function A(m){let l=U();for(;;){sk();let o=S[I],q=S[I+1];if((o=='<'||o=='>')&&q=='='||o=='<'&&q=='>')o+=q;let p=P[o];if(p<m||!p)return l;I+=o.length;l=[o,l,A(p+1)]}}
function U(){sk();let c=S[I];if('-+'.includes(c)){I++;let x=U();return c=='-'?['u',x]:['p',x]}let l=O();while(sk(),S[I]=='%'){I++;l=['%',l]}return l}
function O(){let c=S[I];
if(c=='('){I++;let x=A(0);if(S[I]==')')I++;return x}
if(c=='"'){I++;let m=/^((?:[^"]|"")*)"/.exec(S.slice(I));I+=m[0].length;return[m[1].replace(/""/g,'"')]}
if(c>='0'&&c<='9'){let m=/^\d+(\.\d+)?/.exec(S.slice(I));I+=m[0].length;return[+m[0]]}
let m=/^\$?[A-Za-z][A-Za-z0-9$]*/.exec(S.slice(I));if(!m)return[M];let w=m[0];I+=w.length;let u=w.toUpperCase();
if(S[I]=='('){I++;let a=[];sk();if(S[I]!==')')for(;;){a.push(A(0));sk();if(S[I]==',')I++;else break}if(S[I]==')')I++;return[u,a]}
if(u=='TRUE'||u=='FALSE')return[u=='TRUE'];
let r=/^\$?([A-Za-z])\$?(\d+)$/.exec(w);
if(r){let C=(r[1].charCodeAt(0)&31)-1,R=+r[2];GS.add(R*32+C);if(S[I]==':'){I++;let m2=/^\$?([A-Za-z])\$?(\d+)/.exec(S.slice(I));if(m2){I+=m2[0].length;let Q=(m2[1].charCodeAt(0)&31)-1,W=+m2[2],c1=Math.min(C,Q),c2=Math.max(C,Q),r1=Math.min(R,W),r2=Math.max(R,W);for(let y=r1;y<=r2;y++)for(let x=c1;x<=c2;x++)GS.add(y*32+x);return['R',c1,r1,c2,r2]}}return['r',R*32+C]}
return[M]}
function val(k){if(k in vals)return vals[k];let c=cells[k];if(typeof c!='object')return vals[k]=c??null;if(cyc.has(k))return vals[k]=Y;try{return vals[k]=ev(c.a)??0}catch(q){return vals[k]=e(q)?q:V}}
function tv(k){let v=val(k);if(e(v))throw v;return v}
const dm=n=>n[0]=='r'?[n[1]&31,n[1]>>5,n[1]&31,n[1]>>5]:n.slice(1)
function co(n){if(n[0]=='r')return[val(n[1])];let g=dm(n),a=[];for(let r=g[1];r<=g[3];r++)for(let c=g[0];c<=g[2];c++)a.push(val(r*32+c));return a}
function lk(v,z,t){let b=-1;for(let i=0;i<z.length;i++){let c=z[i];if(c===null||e(c)||typeof c!==typeof v)continue;let d=K(c,v);if(!t){if(!d)return i}else{if(d*t>0)break;b=i}}return b}
const gi=a=>Math.trunc(N(ev(a)))
function ev(n){if(n.length<2){let v=n[0];if(e(v))throw v;return v}let t=n[0],l=n[1];
if(t=='r')return tv(l);
if(t=='%')return N(ev(l))/100;
if(t=='u')return -N(ev(l));
if(t=='p')return ev(l);
if(n.length==2)return cl(t,l);
if(t=='R')throw V;
let a=ev(l),b;try{b=ev(n[2])}catch(q){P[t]>2&&N(a);throw q}
if(t=='&')return T(a)+T(b);
let c=K(a,b),z={'=':c==0,'<>':c!=0,'<':c<0,'>':c>0,'<=':c<=0,'>=':c>=0}[t];if(z!==undefined)return z;
let x=N(a),y=N(b),w={'+':x+y,'-':x-y,'*':x*y,'/':x/y}[t];
if(w!==undefined){if(t=='/'&&y==0)throw D;return J(w)}
if(x==0&&y==0)throw Q;if(x==0&&y<0)throw D;let s=x**y;if(s!=s||!isFinite(s))throw Q;return s}
function W(A,f){for(let a of A)if(F(a))for(let v of co(a))f(v,1);else{let v;try{v=ev(a)}catch(q){v=e(q)?q:V}f(v,0)}}
function cl(f,A){let ac=(a,b)=>{if(A.length<a||A.length>b)throw V};
if(f=='SUM'||f=='AVERAGE'||f=='MIN'||f=='MAX'){let s=0,n=0,mn=1/0,mx=-1/0,ad=x=>{s+=x;n++;if(x<mn)mn=x;if(x>mx)mx=x};
W(A,(v,r)=>{if(e(v))throw v;if(r){if(typeof v=='number')ad(v)}else ad(N(v))});
if(f=='SUM')return J(s);if(f=='AVERAGE'){if(!n)throw D;return J(s/n)}return n?(f=='MIN'?mn:mx):0}
if(f=='COUNT'){let n=0;W(A,(v,r)=>{if(e(v))return;if(r){if(typeof v=='number')n++}else if(typeof v=='number'||typeof v=='boolean')n++;else if(typeof v=='string'){try{N(v);n++}catch(q){}}});return n}
if(f=='IF'){ac(2,3);if(B(ev(A[0])))return ev(A[1]);return A.length==3?ev(A[2]):!1}
if(f=='VLOOKUP'){ac(3,4);let v=ev(A[0]);if(v===null)throw X;let t=A[1];if(!F(t))throw V;let c=gi(A[2]),ap=!0;if(A.length==4)ap=B(ev(A[3]));if(c<1)throw V;let g=dm(t);if(c>g[2]-g[0]+1)throw G;let p=lk(v,co(['R',g[0],g[1],g[0],g[3]]),ap?1:0);if(p<0)throw X;return tv((g[1]+p)*32+g[0]+c-1)}
if(f=='INDEX'){ac(2,3);let t=A[0];if(!F(t))throw V;let g=dm(t),h=g[3]-g[1]+1,w=g[2]-g[0]+1,r=gi(A[1]),c=1;if(A.length==3)c=gi(A[2]);else if(h==1&&w>1){c=r;r=1}if(r<1||c<1)throw V;if(r>h||c>w)throw G;return tv((g[1]+r-1)*32+g[0]+c-1)}
if(f=='MATCH'){ac(2,3);let v=ev(A[0]);if(v===null)throw X;let t=A[1];if(!F(t))throw V;let ty=1;if(A.length==3){let x=gi(A[2]);ty=x==0?0:x<0?-1:1}let g=dm(t);if(g[3]-g[1]>0&&g[2]-g[0]>0)throw X;let p=lk(v,co(t),ty);if(p<0)throw X;return p+1}
if(f=='CONCAT'){let s='';W(A,v=>{if(e(v))throw v;s+=T(v)});return s}
if(f=='LEFT'||f=='RIGHT'){ac(1,2);let s=T(ev(A[0])),n=1;if(A.length==2)n=gi(A[1]);if(n<0)throw V;return f=='LEFT'?s.slice(0,n):s.slice(-n||s.length)}
if(f=='LEN'){ac(1,1);return T(ev(A[0])).length}
if(f=='DATE'){ac(3,3);let y=gi(A[0]),m=gi(A[1]),d=gi(A[2]);if(y<1900||y>9999)throw Q;let t=y*12+m-1;y=L(t/12);m=t-y*12+1;let s=(Date.UTC(y,m-1,d)-D0)/864e5;if(s<61||s>2958465)throw Q;return s}
if(f=='YEAR'||f=='MONTH'||f=='DAY'){ac(1,1);let s=L(N(ev(A[0])));if(s<61||s>2958465)throw Q;let g=new Date(D0+s*864e5);return f<'M'?g.getUTCDate():f<'Y'?g.getUTCMonth()+1:g.getUTCFullYear()}
throw M}
for(let id of fs.readdirSync('/input')){let txt=fs.readFileSync('/input/'+id+'/workbook.txt','utf8'),order=[],edges={};
cells={};cyc=new Set();vals={};
for(let ln of txt.split('\n')){let[ref,ct]=ln.split('\t');if(ct==null)continue;let c=ref.charCodeAt(0)-65,r=+ref.slice(1),key=r*32+c;
if(ct[0]=='='){order.push(key);S=ct.slice(1);I=0;GS=new Set();cells[key]={a:A(0)};edges[key]=[...GS]}else cells[key]=ct[0]=="'"?ct.slice(1):({TRUE:true,FALSE:false})[ct]??(/^-?\d+(\.\d+)?$/.test(ct)?+ct:ct)}
for(let key in edges){let k=+key,s=new Set([k]),f=x=>x==k||s.has(x)?x==k:(s.add(x),edges[x]||[]).some(f);if(edges[key].some(f))cyc.add(k)}
let out='',o='/output/'+id;
for(let key of order){let v=val(key);out+=String.fromCharCode(65+(key&31))+(key>>5)+'\t'+(typeof v=='number'?v+'':typeof v=='string'?JSON.stringify(v):typeof v=='boolean'?v?'TRUE':'FALSE':v.e)+'\n'}
fs.mkdirSync(o,{recursive:true});fs.writeFileSync(o+'/values.txt',out)}
