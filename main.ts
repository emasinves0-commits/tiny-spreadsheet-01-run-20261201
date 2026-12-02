import{readFileSync,writeFileSync,mkdirSync,readdirSync}from'node:fs';
const ERR='#DIV/0! #VALUE! #REF! #NAME? #N/A #NUM! #CIRC!'.split(' '),NUM_RE=/^\s*([+-]?(\d+\.?\d*|\.\d+)(e[+-]?\d+)?)\s*(%?)\s*$/i;
const OPS='= <> < > <= >= & + - * / ^'.split(' '),FN='SUM AVERAGE MIN MAX COUNT CONCAT IF VLOOKUP INDEX MATCH LEFT RIGHT LEN DATE YEAR MONTH DAY'.split(' '),MN='00000023221113111';
const isN=v=>typeof v==='number',isS=v=>typeof v==='string',isB=v=>typeof v==='boolean',bad=e=>{throw e;};
const tn=v=>{if(!isS(v))return +v;const m=NUM_RE.exec(v);if(!m)bad(1);return +m[1]/(m[4]?100:1);},tt=v=>isS(v)?v:v===null?'':isB(v)?(v?'TRUE':'FALSE'):''+Number(v.toPrecision(15)),tb=v=>{if(!isS(v))return !!v;const u=v.toUpperCase();if(u==='TRUE'||u==='FALSE')return u==='TRUE';bad(1);};
const ti=v=>Math.trunc(tn(v)),fin=x=>{if(!isFinite(x))bad(5);return x;},rk=v=>isN(v)?0:isS(v)?1:2;
const cs=(a,b)=>{if(isN(a))return a<b?-1:a>b?1:0;if(isS(a)){const x=a.toLowerCase(),y=b.toLowerCase();return x<y?-1:x>y?1:0;}return a===b?0:a?1:-1;},cmp=(i,a,b)=>{if(a===null)a=[0,'',false][rk(b)];if(b===null)b=[0,'',false][rk(a)];const c=rk(a)-rk(b)||cs(a,b);return [c===0,c!==0,c<0,c>0,c<=0,c>=0][i];};
const mc=(F,C,cy)=>{
const col=new Map(),path=[];
const vis=cl=>{col.set(cl.k,1);path.push(cl.k);
for(const dk of cl.dp){const d=C.get(dk),c=d&&d.fn?col.get(dk)||0:2;
if(c===1)for(let j=path.indexOf(dk);j<path.length;j++)cy.add(path[j]);else if(!c)vis(d);}
path.pop();col.set(cl.k,2);};
for(const f of F)if(!col.get(f.k))vis(f);
},rw=tx=>{
const C=new Map(),F=[],cy=new Set(),mm=new Map();
const gc=(c,r)=>{const cl=C.get(r*32+c);
if(!cl||!cl.fn)return cl?cl.v:null;
const k=cl.k;
if(cy.has(k))bad(6);
const m=mm.get(k);
if(m!==undefined)return m&&typeof m==='object'?bad(m.e):m;
try{const v=cl.fn()??0;mm.set(k,v);return v;}catch(e){mm.set(k,{e});bad(e);}
},rv=d=>{const o=[];for(let r=d[1];r<=d[3];r++)for(let c=d[0];c<=d[2];c++){try{o.push({v:gc(c,r)});}catch(e){o.push({e});}}return o;},lkx=(v,d,t)=>{
let f=-1,i=0;
for(const c of rv(d)){
if(!('e' in c)&&c.v!==null&&typeof c.v===typeof v){const s=cs(c.v,v);
if(t===0){if(s===0)return i;}else if(t>0?s<=0:s>=0)f=i;else break;}
i++;}
return f<0?bad(4):f;
},ar=(i,a,y)=>{const b=tn(y);
if(i===10){if(b===0)bad(0);return fin(a/b);}
if(i===11){if(a===0){if(b===0)bad(5);if(b<0)bad(0);return 0;}return fin(a**b);}
return fin(i===7?a+b:i===8?a-b:a*b);
},acc=(fi,P)=>{
let sum=0,cnt=0,mn=1/0,mx=-1/0,out='';
const add=x=>{sum+=x;cnt++;mn=x<mn?x:mn;mx=x>mx?x:mx;};
for(const x of P){
if(x.length){for(const cl of rv(x)){
if('e' in cl&&fi!==4)bad(cl.e);else if(fi===5)out+=tt(cl.v);else if(isN(cl.v))fi===4?cnt++:add(cl.v);}}
else if(fi===4){try{const v=x();if(v!==null){tn(v);cnt++;}}catch{}}
else if(fi===5)out+=tt(x());else add(tn(x()));}
return fi===4?cnt:fi===5?out:fi===0?fin(sum):fi===1?(cnt?fin(sum/cnt):bad(0)):(cnt?(fi===2?mn:mx):0);
},vm=(isV,vf,d,xf,yf)=>{
const value=vf();
if(value===null)bad(4);if(!d)bad(1);
if(isV){const col=ti(xf()),type=yf&&!tb(yf())?0:1;
if(col<1)bad(1);if(col>d[2]-d[0]+1)bad(2);
return gc(d[0]+col-1,d[1]+lkx(value,[d[0],d[1],d[0],d[3]],type));}
const type=xf?Math.sign(ti(xf())):1;
if(d[3]>d[1]&&d[2]>d[0])bad(4);
return lkx(value,d,type)+1;
},ix=(d,rf,cf)=>{
if(!d)bad(1);
const w=d[2]-d[0]+1,h=d[3]-d[1]+1,x=ti(rf());
let row,col;
if(cf){row=x;col=ti(cf());}else{const hz=h===1&&w>1;row=hz?1:x;col=hz?x:1;}
if(row<1||col<1)bad(1);if(row>h||col>w)bad(2);
return gc(d[0]+col-1,d[1]+row-1);
},bc=(i,l,r)=>i===6?`(tt(${l})+tt(${r}))`:i<6?`cmp(${i},${l},${r})`:`ar(${i},tn(${l}),${r})`,cf=(name,A)=>{
const fi=FN.indexOf(name);
if(fi<0)return 'bad(3)';
const mn=+MN[fi];
if(A.length<mn||A.length>(fi<6?1e9:mn+(fi<12?1:0)))return 'bad(1)';
const [c0,c1,c2,c3]=A.map(a=>a[0]),th=i=>A[i]?`()=>${A[i][0]}`:'null',dm=i=>A[i][1]?`[${A[i][1]}]`:'null';
if(fi<6)return `acc(${fi},[${A.map(a=>a[1]?`[${a[1]}]`:`()=>${a[0]}`).join(',')}])`;
if(fi===6)return `(tb(${c0})?${c1}:${c2||'false'})`;
if(fi===7)return `vm(1,()=>${c0},${dm(1)},()=>${c2},${th(3)})`;
if(fi===8)return `ix(${dm(0)},()=>${c1},${th(2)})`;
if(fi===9)return `vm(0,()=>${c0},${dm(1)},${th(2)},null)`;
if(fi<12)return `(()=>{const s=tt(${c0}),n=${c1?`ti(${c1})`:'1'};if(n<0)bad(1);return ${fi===10?'s.slice(0,n)':"n===0?'':s.slice(-n)"};})()`;
if(fi===12)return `tt(${c0}).length`;
if(fi===13)return `(()=>{const y=ti(${c0}),m=ti(${c1}),d=ti(${c2});if(y<1900||y>9999)bad(5);const s=Date.UTC(y,m-1,d)/864e5+25569;if(!isFinite(s)||s<61||s>2958465)bad(5);return s;})()`;
return `(()=>{const s=Math.floor(tn(${c0}));if(s<61||s>2958465)bad(5);const d=new Date((s-25569)*864e5);return [d.getUTCFullYear(),d.getUTCMonth()+1,d.getUTCDate()][${fi-14}];})()`;
},cp=(src,dp)=>{
let p=0;
const skip=()=>{while(src[p]===' ')p++;},ex=min=>{
let l=un();
for(;;){skip();
const m=/^(<=|>=|<>|[-+*/^&<>=])/.exec(src.slice(p));
if(!m)return l;
const i=OPS.indexOf(m[1]),pv=i<6?1:i<7?2:i<9?3:i<11?4:5;
if(pv<min)return l;
p+=m[1].length;
l=[bc(i,l[0],ex(pv+1)[0]),null];}
},un=()=>{
skip();
if('+-'.includes(src[p]))return [src[p++]==='+'?un()[0]:`(-tn(${un()[0]})||0)`,null];
let x=pr();
while(skip(),src[p]==='%'){p++;x=[`(tn(${x[0]})/100)`,null];}
return x;
},pr=()=>{
skip();
const m=/^(?:(\d+\.?\d*)|"((?:[^"]|"")*)"|\$?([A-Za-z])\$?([1-9]\d{0,2})(?::\$?([A-Za-z])\$?([1-9]\d{0,2}))?(?![\w.(])|([A-Za-z][\w.]*))/.exec(src.slice(p));
if(!m){p++;const e=ex(1);skip();p++;return e;}
p+=m[0].length;
if(m[1])return [`${+m[1]}`,null];
if(m[2]!==undefined)return [JSON.stringify(m[2].replaceAll('""','"')),null];
if(m[3]){const a=m[3].charCodeAt(0)&31,b=+m[4];
if(m[5]){const c=m[5].charCodeAt(0)&31,d=+m[6],dms=[a<c?a:c,b<d?b:d,a<c?c:a,b<d?d:b];
for(let r=dms[1];r<=dms[3];r++)for(let cc=dms[0];cc<=dms[2];cc++)dp.push(r*32+cc);
return ['bad(1)',dms];}
dp.push(b*32+a);
return [`gc(${a},${b})`,[a,b,a,b]];}
const nm=m[7].toUpperCase();
skip();
if(src[p]==='('){p++;const A=[];
skip();
while(src[p]!==')'){A.push(ex(1));skip();if(src[p]===',')p++;skip();}
p++;
return [cf(nm,A),null];}
return [nm==='TRUE'?'true':nm==='FALSE'?'false':'bad(3)',null];
};
return eval('()=>'+ex(1)[0]);
};
for(const m of tx.matchAll(/^([A-Z])(\d+)\t(.*)$/gm)){
const c=m[1].charCodeAt(0)-64,r=+m[2],ct=m[3],cl={ref:m[1]+m[2],c,r,k:r*32+c};
if(ct[0]==='='){cl.dp=[];cl.fn=cp(ct.slice(1),cl.dp);F.push(cl);}
else if(ct[0]==="'")cl.v=ct.slice(1);
else if(ct==='TRUE'||ct==='FALSE')cl.v=ct==='TRUE';
else cl.v=/^-?\d+(\.\d+)?$/.test(ct)?+ct:ct;
C.set(cl.k,cl);}
mc(F,C,cy);
return F.map(f=>{let s;
try{const v=gc(f.c,f.r);s=isN(v)?''+v:isB(v)?(v?'TRUE':'FALSE'):JSON.stringify(v);}catch(e){s=ERR[e];}
return f.ref+'\t'+s;}).join('\n')+'\n';
};
const ID=process.env.MAKEFUN_INPUT_DIR||'/input',OD=process.env.MAKEFUN_OUTPUT_DIR||'/output';
for(const id of readdirSync(ID,{withFileTypes:true}).filter(d=>d.isDirectory()).map(d=>d.name)){
mkdirSync(`${OD}/${id}`,{recursive:true});
writeFileSync(`${OD}/${id}/values.txt`,rw(readFileSync(`${ID}/${id}/workbook.txt`,'utf8')),'utf8');
}
