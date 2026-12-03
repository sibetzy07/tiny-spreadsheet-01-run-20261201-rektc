import{mkdirSync,readdirSync,readFileSync,writeFileSync}from"fs";
const E=e=>({e}),I=v=>v&&v.e;
const[D,V,R,N,A,U,C]=["#DIV/0!","#VALUE!","#REF!","#NAME?","#N/A","#NUM!","#CIRC!"].map(E);
const F=x=>isFinite(x)?x:U;
const cc=s=>[s.charCodeAt(0)-64,+s.slice(1)];
const TR=/\s*(?:(\d+(?:\.\d+)?)|"([^"]*)"|(\$?[A-Z]\$?\d+(?::\$?[A-Z]\$?\d+)?)(?![A-Za-z0-9_.(])|([A-Za-z_]\w*)|(<>|<=|>=|[-+*/^&=<>%(),]))/y;
function T(s){let o=[],a=0,m;while(a<s.length){TR.lastIndex=a;m=TR.exec(s);if(!m)throw 0;a=TR.lastIndex;o.push(m[1]?["n",+m[1]]:m[2]?["s",m[2]]:m[3]?["r",m[3].replaceAll("$","")]:m[4]?["w",m[4]]:["o",m[5]]);}return o;}
function P(s){let t=T(s),i=0;
let is=v=>t[i]&&t[i][0]=="o"&&t[i][1]==v;
let ex=v=>{if(!is(v))throw 0;i++;};
let bn=(n,o)=>()=>{let a=n();while(t[i]&&t[i][0]=="o"&&o.includes(t[i][1])){let q=t[i++][1];a=["b",q,a,n()];}return a;};
let pr=()=>{let x=t[i++];if(!x)throw 0;
if(x[0]=="n"||x[0]=="s")return["l",x[1]];
if(x[0]=="r"){let p=x[1].split(":");if(p.length<2)return["r",...cc(p[0])];return["R",...cc(p[0]),...cc(p[1])];}
if(x[0]=="w"){if(is("(")){i++;let g=[];if(!is(")"))do{g.push(cm());}while(is(",")&&i++);ex(")");return["f",x[1],g];}return x[1]=="TRUE"||x[1]=="FALSE"?["l",x[1]=="TRUE"]:["l",N];}
if(x[1]=="("){let e=cm();ex(")");return e;}throw 0;};
let un=()=>is("-")?(i++,["b","-",["l",0],un()]):pr();
let pc=()=>{let a=un();while(is("%")){i++;a=["b","/",a,["l",100]];}return a;};
let pw=bn(pc,"^"),pd=bn(pw,"*/"),sm=bn(pd,"+-"),cn=bn(sm,"&");
let cm=bn(cn,"=<><><=>=");
let e=cm();if(t[i])throw 0;return e;}
let CO=s=>s[0]=="'"?s.slice(1):{TRUE:true,FALSE:false}[s]??(s!==""&&!isNaN(s)?+s:s);
function S(cells){
let at=[];
for(let cl of cells){let f=cl[3][0]=="=";at[cl[2]*32+cl[1]]={f,a:f?P(cl[3].slice(1)):null,v:f?undefined:CO(cl[3])};}
let vl=(c,r)=>{let x=at[r*32+c];if(!x)return null;if(!x.f)return x.v;if(x.g)return C;if(x.v===undefined){x.g=1;x.v=ev(x.a);x.g=0;x.v??=0;}return x.v;};
let NT=/^\s*(\d+(?:\.\d+)?)\s*(%?)\s*$/;
let n2=v=>{if(typeof v=="number")return v;if(v===null)return 0;if(I(v))return v;if(typeof v=="boolean")return+v;let m=NT.exec(v);return m?+m[1]/(m[2]?100:1):V;};
let t2=v=>typeof v=="string"?v:v===null?"":I(v)?v:typeof v=="boolean"?v?"TRUE":"FALSE":""+ +v.toPrecision(15);
let b2=v=>typeof v=="boolean"?v:I(v)?v:v===null?false:typeof v=="number"?v!=0:v.toUpperCase()=="TRUE"?true:v.toUpperCase()=="FALSE"?false:V;
let rk=v=>typeof v=="number"?0:typeof v=="string"?1:2;
let or=(a,b)=>{a=a??[0,"",false][rk(b)];b=b??[0,"",false][rk(a)];let x=rk(a),y=rk(b);if(x!=y)return x<y?-1:1;if(x==1)a=a.toLowerCase(),b=b.toLowerCase();return a<b?-1:a>b?1:0;};
let rc=n=>n[0]=="R"?n:null;
let cs=q=>{let o=[];for(let r=q[2];r<=q[4];r++)for(let c=q[1];c<=q[3];c++)o.push(vl(c,r));return o;};
let ns=a=>{let o=[];for(let g of a){let q=rc(g);if(q){for(let v of cs(q)){if(I(v))return v;typeof v=="number"&&o.push(v);}}else{let v=n2(ev(g));if(I(v))return v;o.push(v);}}return o;};
let lk=(v,l,t)=>{let f=-1;for(let k=0;k<l.length;k++){let x=l[k];if(x===null||I(x)||rk(x)!=rk(v))continue;let o=or(x,v);if(t==0){if(o==0)return k;}else if(t==1?o<=0:o>=0)f=k;else break;}return f;};
let W=a=>{let v=n2(ev(a));return I(v)?v:v|0;};
let ag=(a,f)=>{let x=ns(a);return I(x)?x:f(x);};
let G={
SUM:a=>ag(a,x=>F(x.reduce((p,q)=>p+q,0))),
AVERAGE:a=>ag(a,x=>x.length?F(x.reduce((p,q)=>p+q,0)/x.length):D),
MIN:a=>ag(a,x=>x.length?Math.min(...x):0),
MAX:a=>ag(a,x=>x.length?Math.max(...x):0),
COUNT:a=>{let n=0;for(let g of a){let q=rc(g);if(q){for(let v of cs(q))n+=typeof v=="number";continue;}let v=ev(g);n+=typeof v=="number"||typeof v=="boolean"||typeof v=="string"&&!I(n2(v));}return n;},
IF:a=>{let c=b2(ev(a[0]));if(I(c))return c;return c?ev(a[1]):ev(a[2]);},
VLOOKUP:a=>{let v=ev(a[0]);if(I(v))return v;if(v===null)return A;let q=rc(a[1]);let c=W(a[2]);if(I(c))return c;let p=a.length<4||b2(ev(a[3]));if(I(p))return p;if(c>q[3]-q[1]+1)return R;let k=lk(v,cs(["R",q[1],q[2],q[1],q[4]]),p?1:0);if(k<0)return A;return vl(q[1]+c-1,q[2]+k);},
INDEX:a=>{let q=rc(a[0]);let r=W(a[1]);if(I(r))return r;let c=a.length==3?W(a[2]):1;if(I(c))return c;if(a.length<3&&q[2]==q[4]&&q[3]>q[1]){c=r;r=1;}if(r<1||c<1)return V;if(r>q[4]-q[2]+1||c>q[3]-q[1]+1)return R;return vl(q[1]+c-1,q[2]+r-1);},
MATCH:a=>{let v=ev(a[0]);if(I(v))return v;if(v===null)return A;let q=rc(a[1]);let t=a.length==3?W(a[2]):1;if(I(t))return t;let k=lk(v,cs(q),Math.sign(t));return k<0?A:k+1;},
CONCAT:a=>{let s="";for(let g of a){let q=rc(g);for(let v of q?cs(q):[ev(g)]){let t=t2(v);if(I(t))return t;s+=t;}}return s;},
LEFT:a=>sd(a,1),RIGHT:a=>sd(a,0),
LEN:a=>{let t=t2(ev(a[0]));return I(t)?t:t.length;},
DATE:a=>{let p=a.map(W);for(let x of p)if(I(x))return x;if(p[0]<1900||p[0]>9999)return U;let s=(Date.UTC(p[0],p[1]-1,p[2])+22091616e5)/864e5;return s<61||s>2958465?U:s;},
YEAR:a=>pt(a,0),MONTH:a=>pt(a,1),DAY:a=>pt(a,2)};
function sd(a,l){let t=t2(ev(a[0]));if(I(t))return t;let n=a.length==2?W(a[1]):1;if(I(n))return n;return l?t.slice(0,n):t.slice(-n);}
function pt(a,k){let n=n2(ev(a[0]));if(I(n))return n;n=Math.floor(n);if(n<61||n>2958465)return U;let s=new Date(-22091616e5+n*864e5).toISOString();return +s.slice([0,5,8][k],[4,7,10][k]);}
function ev(n){switch(n[0]){
case"l":return n[1];
case"r":return vl(n[1],n[2]);
case"R":return V;
case"f":return(G[n[1]]||(()=>N))(n[2]);
case"b":return bn(n[1],n[2],n[3]);}throw 0;}
function bn(o,a,b){
if(o=="&"){let s=t2(ev(a));if(I(s))return s;let t=t2(ev(b));return I(t)?t:s+t;}
if("=<>".includes(o[0])){let x=ev(a);if(I(x))return x;let y=ev(b);if(I(y))return y;let p=or(x,y);return{"=":p==0,"<>":p!=0,"<":p<0,">":p>0,"<=":p<=0,">=":p>=0}[o];}
let x=n2(ev(a));if(I(x))return x;let y=n2(ev(b));if(I(y))return y;
return o=="+"?F(x+y):o=="-"?F(x-y):o=="*"?F(x*y):o=="/"?y==0?D:F(x/y):x==0?y==0?U:y<0?D:0:F(Math.pow(x,y));}
return vl;}
let fm=v=>I(v)?v.e:typeof v=="boolean"?v?"TRUE":"FALSE":typeof v=="string"?'"'+v+'"':v===null?"0":""+v;
let{MAKEFUN_INPUT_DIR:IN="/input",MAKEFUN_OUTPUT_DIR:OU="/output"}=process.env;
for(let id of readdirSync(IN)){
let cs=[];for(let line of readFileSync(IN+"/"+id+"/workbook.txt","utf8").split("\n")){if(!line)continue;let t=line.indexOf("\t");cs.push([line.slice(0,t),line.charCodeAt(0)-64,+line.slice(1,t),line.slice(t+1)]);}
let sh=S(cs);mkdirSync(OU+"/"+id,{recursive:true});
writeFileSync(OU+"/"+id+"/values.txt",cs.filter(x=>x[3][0]=="=").map(x=>x[0]+"\t"+fm(sh(x[1],x[2]))+"\n").join(""));}
