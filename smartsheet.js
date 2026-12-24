// SmartSheet: spreadsheet workspace for Maintenance Vault.
// All Firebase handles are passed in from index.html (no second Firebase init).

/* ---------- helpers ---------- */
export const C2L=n=>{let s="";while(n>0){const m=(n-1)%26;s=String.fromCharCode(65+m)+s;n=Math.floor((n-1)/26)}return s};
export const L2C=s=>[...s.toUpperCase()].reduce((a,ch)=>a*26+ch.charCodeAt(0)-64,0);
class XErr{constructor(c){this.err=c}}
const isErr=v=>v instanceof XErr;
const esc=s=>String(s==null?"":s).replace(/[&<>"']/g,c=>({"&":"&amp;","<":"&lt;",">":"&gt;",'"':"&quot;","'":"&#39;"}[c]));

/* ---------- formula engine ---------- */
const TOK=[["num",/^\d+(\.\d+)?(e[+-]?\d+)?/i],["str",/^"(?:[^"]|"")*"/],["err",/^#[A-Z0-9\/]+[!?]?/],
 ["ref",/^(?:(?:'[^']+'|[A-Za-z_][\w.]*)!)?\$?[A-Za-z]{1,3}\$?\d+(?::\$?[A-Za-z]{1,3}\$?\d+)?(?![\w(])/],
 ["id",/^[A-Za-z_][\w.]*/],["op",/^(<=|>=|<>|[-+*\/^&%=<>(),])/]];
function tok(src){const out=[];let s=src;while(s.length){const sp=(s.match(/^\s*/)||[""])[0];s=s.slice(sp.length);if(!s.length)break;
  let hit=false;for(const [t,re] of TOK){const m=s.match(re);if(m){out.push({t,v:m[0],sp});s=s.slice(m[0].length);hit=true;break}}
  if(!hit)throw new XErr("#ERROR!")}return out}
function parseRef(v){const m=v.match(/^(?:('[^']+'|[^!]+)!)?(.+)$/),sh=m[1]?m[1].replace(/^'|'$/g,""):null,parts=m[2].split(":").map(p=>{const q=p.match(/^\$?([A-Za-z]+)\$?(\d+)$/);return[+q[2],L2C(q[1])]});
  const a=parts[0],b=parts[1]||parts[0];return{sh,r1:Math.min(a[0],b[0]),c1:Math.min(a[1],b[1]),r2:Math.max(a[0],b[0]),c2:Math.max(a[1],b[1]),one:parts.length===1}}
const PREC={"=":1,"<>":1,"<":1,">":1,"<=":1,">=":1,"&":2,"+":3,"-":3,"*":4,"/":4,"^":5};
function parse(src){const T=tok(src);let p=0;const peek=()=>T[p],isOp=v=>T[p]&&T[p].t==="op"&&T[p].v===v;
  function prim(){const t=T[p++];if(!t)throw new XErr("#ERROR!");
    if(t.t==="num")return{n:"num",v:parseFloat(t.v)};
    if(t.t==="str")return{n:"str",v:t.v.slice(1,-1).replace(/""/g,'"')};
    if(t.t==="err")throw new XErr(t.v);
    if(t.t==="ref")return Object.assign({n:"ref"},parseRef(t.v));
    if(t.t==="id"){if(isOp("(")){p++;const a=[];if(!isOp(")")){do{a.push(expr(0))}while(isOp(",")&&++p)}if(!isOp(")"))throw new XErr("#ERROR!");p++;return{n:"call",f:t.v.toUpperCase(),a}}
      const u=t.v.toUpperCase();if(u==="TRUE"||u==="FALSE")return{n:"bool",v:u==="TRUE"};throw new XErr("#NAME?")}
    if(t.v==="("){const e=expr(0);if(!isOp(")"))throw new XErr("#ERROR!");p++;return e}
    if(t.v==="-")return{n:"neg",e:expr(5)};if(t.v==="+")return expr(5);throw new XErr("#ERROR!")}
  function expr(min){let l=prim();for(;;){while(isOp("%")){p++;l={n:"pct",e:l}}const t=peek();if(!t||t.t!=="op"||!(t.v in PREC)||PREC[t.v]<=min)break;p++;
      l={n:"bin",o:t.v,l,r:expr(t.v==="^"?PREC[t.v]-1:PREC[t.v])}}return l}
  const e=expr(0);if(p!==T.length)throw new XErr("#ERROR!");return e}
const toNum=v=>{if(isErr(v))throw v;if(v==null||v==="")return 0;if(typeof v==="boolean")return v?1:0;if(typeof v==="number")return v;const n=Number(String(v).trim().replace(/,/g,""));if(isNaN(n))throw new XErr("#VALUE!");return n};
const toStr=v=>{if(isErr(v))throw v;return v==null?"":typeof v==="boolean"?(v?"TRUE":"FALSE"):String(v)};
const toBool=v=>{if(isErr(v))throw v;if(typeof v==="boolean")return v;if(typeof v==="number")return v!==0;if(v==null)return false;const u=String(v).toUpperCase();return u==="TRUE"?true:u==="FALSE"?false:u!==""};
const cmp=(a,b,o)=>{if(isErr(a))throw a;if(isErr(b))throw b;let x=a,y=b;if(typeof x==="string"||typeof y==="string"){x=toStr(x).toLowerCase();y=toStr(y).toLowerCase()}else{x=toNum(x);y=toNum(y)}
  return o==="="?x===y:o==="<>"?x!==y:o==="<"?x<y:o===">"?x>y:o==="<="?x<=y:x>=y};
export function makeCalc(model){
  const memo=new Map(),stack=new Set(),asts=new Map();
  const sheetOf=n=>n?model.sheets.find(s=>s.name.toLowerCase()===n.toLowerCase()):null;
  const ast=f=>{if(!asts.has(f))asts.set(f,parse(f));return asts.get(f)};
  function get(sh,r,c){const cl=sh.cells[r+","+c];if(!cl)return null;if(cl.f==null)return cl.v==null?null:cl.v;
    const k=sh.name+"!"+r+","+c;if(memo.has(k))return memo.get(k);if(stack.has(k))return new XErr("#CIRC!");
    stack.add(k);let v;try{v=ev(ast(cl.f),sh)}catch(e){v=e instanceof XErr?e:new XErr("#ERROR!")}stack.delete(k);memo.set(k,v);return v}
  const scalar=x=>{if(x&&x.rng){throw new XErr("#VALUE!")}if(isErr(x))throw x;return x};
  function ev(n,sh){switch(n.n){
    case"num":case"str":case"bool":return n.v;
    case"ref":{const t=n.sh?sheetOf(n.sh):sh;if(!t)throw new XErr("#REF!");if(n.one)return get(t,n.r1,n.c1);const a=[];for(let r=n.r1;r<=n.r2;r++)for(let c=n.c1;c<=n.c2;c++)a.push(get(t,r,c));return{rng:a}}
    case"neg":return -toNum(scalar(ev(n.e,sh)));
    case"pct":return toNum(scalar(ev(n.e,sh)))/100;
    case"bin":{const a=scalar(ev(n.l,sh)),b=scalar(ev(n.r,sh)),o=n.o;
      if(o==="&")return toStr(a)+toStr(b);if(PREC[o]===1)return cmp(a,b,o);
      const x=toNum(a),y=toNum(b);if(o==="+")return x+y;if(o==="-")return x-y;if(o==="*")return x*y;if(o==="/"){if(y===0)throw new XErr("#DIV/0!");return x/y}return Math.pow(x,y)}
    case"call":return call(n,sh)}throw new XErr("#ERROR!")}
  function call(n,sh){const F=n.f;
    if(F==="IF"){const c=toBool(scalar(ev(n.a[0],sh)));return c?(n.a[1]?scalar(ev(n.a[1],sh)):true):(n.a[2]?scalar(ev(n.a[2],sh)):false)}
    const nums=[],all=[];let cnt=0,cntA=0;
    for(const a of n.a){const v=ev(a,sh);if(v&&v.rng){for(const x of v.rng){if(isErr(x))throw x;if(typeof x==="number")nums.push(x);if(x!=null&&x!=="")cntA++}}
      else{if(isErr(v))throw v;if(F==="COUNT"){if(typeof v==="number")nums.push(v)}else if(F==="COUNTA"){if(v!=null&&v!=="")cntA++}else all.push(v);if(F!=="COUNT"&&F!=="COUNTA"&&F!=="ROUND"&&F!=="ABS")nums.push(toNum(v))}}
    switch(F){case"SUM":return nums.reduce((s,x)=>s+x,0);
      case"AVERAGE":if(!nums.length)throw new XErr("#DIV/0!");return nums.reduce((s,x)=>s+x,0)/nums.length;
      case"COUNT":return nums.length;case"COUNTA":return cntA;
      case"MIN":return nums.length?Math.min(...nums):0;case"MAX":return nums.length?Math.max(...nums):0;
      case"ABS":return Math.abs(toNum(scalar(ev(n.a[0],sh))));
      case"ROUND":{const x=toNum(scalar(ev(n.a[0],sh))),d=n.a[1]?toNum(scalar(ev(n.a[1],sh))):0,m=Math.pow(10,d);return Math.round(x*m)/m}}
    throw new XErr("#NAME?")}
  return{get,eval:(f,sh)=>{try{const v=ev(ast(f),sh);return v&&v.rng?new XErr("#VALUE!"):v}catch(e){return e instanceof XErr?e:new XErr("#ERROR!")}}}}

// Rewrite cell references in a formula after rows/columns are inserted or deleted.
export function shiftFormula(f,ownName,target,axis,at,n,del){
  let toks;try{toks=tok(f)}catch(e){return f}
  const map=(i,isEnd)=>del?(i<at?i:i>=at+n?i-n:(isEnd?at-1:at)):(i>=at?i+n:i);
  return toks.map(t=>{if(t.t!=="ref")return t.sp+t.v;
    const m=t.v.match(/^(?:('[^']+'|[^!]+)!)?(.+)$/),shn=m[1]?m[1].replace(/^'|'$/g,""):ownName;
    if(shn.toLowerCase()!==target.toLowerCase())return t.sp+t.v;
    const parts=m[2].split(":").map(p=>p.match(/^(\$?)([A-Za-z]+)(\$?)(\d+)$/));
    const out=parts.map((q,k)=>{let r=+q[4],c=L2C(q[2]);const isEnd=parts.length>1&&k===1;
      if(axis==="r"){if(del&&parts.length===1&&r>=at&&r<at+n)return null;r=map(r,isEnd)}else{if(del&&parts.length===1&&c>=at&&c<at+n)return null;c=map(c,isEnd)}
      return{r,c,q}});
    if(out.some(o=>o===null)||out.some(o=>o.r<1||o.c<1)||(out.length>1&&(out[0].r>out[1].r||out[0].c>out[1].c)))return t.sp+"#REF!";
    return t.sp+(m[1]?m[1]+"!":"")+out.map(o=>o.q[1]+C2L(o.c)+o.q[3]+o.r).join(":")}).join("")}

// Move relative references (used when copying, filling or pasting formulas).
export function moveFormula(f,dr,dc){let toks;try{toks=tok(f)}catch(e){return f}
  return toks.map(t=>{if(t.t!=="ref")return t.sp+t.v;const m=t.v.match(/^(?:('[^']+'|[^!]+)!)?(.+)$/);
    const out=m[2].split(":").map(p=>{const q=p.match(/^(\$?)([A-Za-z]+)(\$?)(\d+)$/);let c=L2C(q[2]),r=+q[4];if(!q[3])r+=dr;if(!q[1])c+=dc;return r<1||c<1?null:q[1]+C2L(c)+q[3]+r});
    if(out.includes(null))return t.sp+"#REF!";return t.sp+(m[1]?m[1]+"!":"")+out.join(":")}).join("")}

/* ---------- number formatting ---------- */
export function fmt(v,nf){
  if(v==null)return "";if(isErr(v))return v.err;if(typeof v==="boolean")return v?"TRUE":"FALSE";if(typeof v==="string")return v;
  nf=nf||"General";const plain=nf.replace(/"[^"]*"/g,"").replace(/\[[^\]]*\]/g,"");
  if(nf!=="General"&&/[dmy]/i.test(plain)&&!/[0#]/.test(plain)){const d=new Date(Date.UTC(1899,11,30)+Math.round(v*86400000)),p=n=>String(n).padStart(2,"0");
    return p(d.getUTCDate())+"-"+p(d.getUTCMonth()+1)+"-"+d.getUTCFullYear()+(/h/i.test(plain)?" "+p(d.getUTCHours())+":"+p(d.getUTCMinutes()):"")}
  if(nf==="General")return String(+v.toFixed(10));
  const first=nf.split(";")[0],pre=(first.match(/^(?:"[^"]*"|[^0#.,%])*/)||[""])[0].replace(/"/g,""),pct=first.includes("%"),x=pct?v*100:v,dm=first.match(/\.([0#]+)/);
  const dec=dm?dm[1].length:(first==="General"||!/[0#]/.test(first)?null:0);
  if(dec==null)return pre+String(+x.toFixed(10))+(pct?"%":"");
  let s=Math.abs(x).toFixed(dec);if(/#,##0|,0/.test(first)){const q=s.split(".");s=q[0].replace(/\B(?=(\d{3})+(?!\d))/g,",")+(q[1]?"."+q[1]:"")}
  return (x<0?"-":"")+pre+s+(pct?"%":"")}

/* ---------- model + import / export ---------- */
export const blankSheet=name=>({name,cells:{},colW:{},rowH:{},merges:[]});
export const blankModel=()=>({v:1,sheets:[blankSheet("Sheet1")]});
const TH={0:"FFFFFF",1:"000000",2:"E7E6E6",3:"44546A",4:"4472C4",5:"ED7D31",6:"A5A5A5",7:"FFC000",8:"5B9BD5",9:"70AD47"};
function argb(c){if(!c)return null;if(c.argb)return "#"+String(c.argb).slice(-6);
  if(c.theme!=null){const h=TH[c.theme]||"000000",tn=c.tint||0,f=v=>Math.round(tn>0?v+(255-v)*tn:v*(1+tn));return "#"+[0,2,4].map(i=>f(parseInt(h.substr(i,2),16)).toString(16).padStart(2,"0")).join("")}return null}
const isDate=v=>Object.prototype.toString.call(v)==="[object Date]";
const serial=d=>(Date.UTC(d.getUTCFullYear(),d.getUTCMonth(),d.getUTCDate(),d.getUTCHours(),d.getUTCMinutes(),d.getUTCSeconds())-Date.UTC(1899,11,30))/86400000;
const autoVal=s=>{if(s==="")return{v:null};if(s[0]==="="&&s.length>1)return{v:null,f:s.slice(1)};if(/^[-+]?\d+(\.\d+)?$/.test(s))return{v:Number(s)};if(/^(true|false)$/i.test(s))return{v:s.toLowerCase()==="true"};return{v:s}};
export function fromGrid(name,rows){const sh=blankSheet(name);rows.forEach((row,i)=>row.forEach((x,j)=>{if(x==null||x==="")return;const cl=typeof x==="string"?autoVal(x):{v:x};if(cl.v==null&&cl.f==null)return;sh.cells[(i+1)+","+(j+1)]=cl}));return sh}
function csvRows(t){const rows=[];let r=[],f="",q=false;for(let i=0;i<t.length;i++){const ch=t[i];
  if(q){if(ch==='"'){if(t[i+1]==='"'){f+='"';i++}else q=false}else f+=ch}
  else if(ch==='"')q=true;else if(ch===","){r.push(f);f=""}else if(ch==="\n"||ch==="\r"){if(ch==="\r"&&t[i+1]==="\n")i++;r.push(f);rows.push(r);r=[];f=""}else f+=ch}
  if(f!==""||r.length){r.push(f);rows.push(r)}return rows}
export const fromCsv=(text,name)=>({v:1,sheets:[fromGrid(name||"Sheet1",csvRows(text.replace(/^\uFEFF/,"")))]});
export function fromXls(XLSX,buf){const wb=XLSX.read(new Uint8Array(buf),{type:"array"});
  return{v:1,sheets:wb.SheetNames.map(n=>fromGrid(n.slice(0,31),XLSX.utils.sheet_to_json(wb.Sheets[n],{header:1,raw:true,defval:null})))}}
function stOf(cell){const f=cell.font||{},fl=cell.fill,al=cell.alignment||{},s={};
  if(f.name&&f.name!=="Calibri")s.ff=f.name;if(al.vertical&&al.vertical!=="bottom")s.va=al.vertical;if(f.bold)s.b=1;if(f.italic)s.i=1;if(f.underline)s.u=1;if(f.size&&f.size!==11)s.fs=f.size;const fc=argb(f.color);if(fc&&fc!=="#000000")s.c=fc;
  if(fl&&fl.type==="pattern"&&fl.pattern==="solid"){const bg=argb(fl.fgColor);if(bg)s.bg=bg}
  if(al.horizontal)s.al=al.horizontal;if(al.wrapText)s.wr=1;if(cell.numFmt&&cell.numFmt!=="General")s.nf=cell.numFmt;
  const b=cell.border;if(b){const o={};for(const k of["top","bottom","left","right"])if(b[k]&&b[k].style)o[k[0]]=[b[k].style,argb(b[k].color)||"#000000"];if(Object.keys(o).length)s.bd=o}
  return Object.keys(s).length?s:undefined}
export async function fromXlsx(ExcelJS,buf){
  const wb=new ExcelJS.Workbook();await wb.xlsx.load(buf);const model={v:1,sheets:[]};
  wb.worksheets.forEach(ws=>{const sh=blankSheet(ws.name);sh.merges=(ws.model.merges||[]).map(String);const v0=ws.views&&ws.views[0];if(v0&&v0.state==="frozen"&&(v0.xSplit||v0.ySplit))sh.freeze={r:v0.ySplit||0,c:v0.xSplit||0};
    for(let j=1;j<=Math.min(ws.columnCount,200);j++){const w=ws.getColumn(j).width;if(w)sh.colW[j]=Math.round(w*7+5)}
    ws.eachRow({includeEmpty:false},(row,i)=>{if(row.height)sh.rowH[i]=Math.round(row.height*1.333);
      row.eachCell({includeEmpty:false},(cell,j)=>{let v=cell.value,f,cl={};
        if(isDate(v)){cl.v=serial(v);}
        else if(v&&typeof v==="object"){if("formula" in v||"sharedFormula" in v){f=v.formula||(cell.formula);cl.v=v.result==null?null:(isDate(v.result)?serial(v.result):v.result);if(f)cl.f=f}
          else if(v.richText)cl.v=v.richText.map(x=>x.text).join("");else if(v.text)cl.v=String(v.text);else if(v.error)cl.v=String(v.error);else return}
        else cl.v=v;
        const s=stOf(cell);if(s)cl.s=s;if(isDate(cell.value)&&!(s&&s.nf)){cl.s=Object.assign(cl.s||{},{nf:"dd-mm-yyyy"})}
        if(cl.v==null&&cl.f==null&&!cl.s)return;sh.cells[i+","+j]=cl})});
    model.sheets.push(sh)});
  if(!model.sheets.length)model.sheets.push(blankSheet("Sheet1"));return model}
function applySt(cell,s){if(!s)return;const f={};if(s.b)f.bold=true;if(s.i)f.italic=true;if(s.u)f.underline=true;if(s.fs)f.size=s.fs;if(s.ff)f.name=s.ff;if(s.c)f.color={argb:"FF"+s.c.slice(1)};
  if(Object.keys(f).length)cell.font=f;if(s.bg)cell.fill={type:"pattern",pattern:"solid",fgColor:{argb:"FF"+s.bg.slice(1)}};
  if(s.al||s.wr||s.va)cell.alignment={horizontal:s.al,vertical:s.va,wrapText:!!s.wr};if(s.nf)cell.numFmt=s.nf;
  if(s.bd){const b={},N={t:"top",b:"bottom",l:"left",r:"right"};for(const k in s.bd)b[N[k]]={style:s.bd[k][0],color:{argb:"FF"+s.bd[k][1].slice(1)}};cell.border=b}}
export async function toXlsx(ExcelJS,model){
  const wb=new ExcelJS.Workbook(),calc=makeCalc(model);
  model.sheets.forEach(sh=>{const ws=wb.addWorksheet(sh.name.slice(0,31));
    for(const j in sh.colW)ws.getColumn(+j).width=Math.max(1,(sh.colW[j]-5)/7);
    for(const i in sh.rowH)ws.getRow(+i).height=sh.rowH[i]/1.333;
    for(const k in sh.cells){const [r,c]=k.split(",").map(Number),cl=sh.cells[k],cell=ws.getCell(r,c),val=calc.get(sh,r,c);
      const dateLike=cl.s&&cl.s.nf&&/[dmy]/i.test(cl.s.nf.replace(/"[^"]*"/g,""))&&!/[0#]/.test(cl.s.nf);
      if(cl.f!=null)cell.value={formula:cl.f,result:isErr(val)?{error:val.err}:val};
      else if(dateLike&&typeof cl.v==="number")cell.value=new Date(Date.UTC(1899,11,30)+Math.round(cl.v*86400000));else cell.value=cl.v;
      applySt(cell,cl.s)}
    (sh.merges||[]).forEach(m=>{try{ws.mergeCells(m)}catch(e){}});if(sh.freeze&&(sh.freeze.r||sh.freeze.c))ws.views=[{state:"frozen",xSplit:sh.freeze.c,ySplit:sh.freeze.r}]});
  return wb.xlsx.writeBuffer()}
export function toCsv(model,si){const sh=model.sheets[si],calc=makeCalc(model);let mr=0,mc=0;
  for(const k in sh.cells){const [r,c]=k.split(",").map(Number);if(r>mr)mr=r;if(c>mc)mc=c}
  const q=s=>/[",\n\r]/.test(s)?'"'+s.replace(/"/g,'""')+'"':s,out=[];
  for(let r=1;r<=mr;r++){const row=[];for(let c=1;c<=mc;c++){const cl=sh.cells[r+","+c];row.push(cl?q(fmt(calc.get(sh,r,c),cl.s&&cl.s.nf)):"")}out.push(row.join(","))}
  return out.join("\r\n")}

/* ---------- Firestore storage (meta doc + chunked JSON parts) ---------- */
const CH=300000;
function store(ctx){const {db,fb}=ctx,col=()=>fb.collection(db,"spreadsheets");
  const part=(id,n)=>fb.doc(db,"spreadsheets",id,"parts",String(n));
  return{
    async create(id,name,model){await fb.setDoc(fb.doc(db,"spreadsheets",id),{owner:ctx.uid,ownerName:ctx.ownerName,name,sheets:model.sheets.length,parts:0,size:0,createdAt:fb.serverTimestamp(),updatedAt:fb.serverTimestamp()});await this.save(id,model,0)},
    async save(id,model,oldParts){const json=JSON.stringify(model),n=Math.max(1,Math.ceil(json.length/CH));
      if(json.length>CH*12)throw new Error("Spreadsheet is too large to save (limit about 3.5 million characters).");
      for(let k=0;k<n;k++)await fb.setDoc(part(id,k),{n:k,d:json.slice(k*CH,(k+1)*CH)});
      await fb.updateDoc(fb.doc(db,"spreadsheets",id),{parts:n,size:json.length,sheets:model.sheets.length,updatedAt:fb.serverTimestamp()});
      for(let k=n;k<(oldParts||0);k++){try{await fb.deleteDoc(part(id,k))}catch(e){}}return n},
    async load(meta){const ps=await Promise.all(Array.from({length:meta.parts||0},(_,k)=>fb.getDoc(part(meta.id,k))));return JSON.parse(ps.map(p=>p.data().d).join(""))},
    async rename(id,name){await fb.updateDoc(fb.doc(db,"spreadsheets",id),{name})},
    async remove(meta){for(let k=0;k<(meta.parts||0);k++){try{await fb.deleteDoc(part(meta.id,k))}catch(e){}}await fb.deleteDoc(fb.doc(db,"spreadsheets",meta.id))},
    watch(cb,err){const q=ctx.isAdmin?col():fb.query(col(),fb.where("owner","==",ctx.uid));return fb.onSnapshot(q,s=>cb(s.docs.map(d=>({id:d.id,...d.data()}))),err)}}}

/* ---------- styles ---------- */
const CSS=`.ss-bar{display:flex;gap:8px;flex-wrap:wrap;align-items:center;margin-bottom:12px}.ss-bar input[type=search]{max-width:260px}
.ss-cards{display:grid;grid-template-columns:repeat(auto-fill,minmax(190px,1fr));gap:10px;margin-bottom:14px}
.ss-card{background:#fff;border:1px solid var(--bd);border-top:3px solid var(--red);border-radius:3px;padding:10px 12px;cursor:pointer}.ss-card b{display:block;overflow:hidden;text-overflow:ellipsis;white-space:nowrap}.ss-card span{font-size:12px;color:var(--mut)}
.ss-edit{background:#fff;border:1px solid var(--bd);border-radius:3px;display:flex;flex-direction:column;height:calc(100vh - 150px);min-height:420px}
.ss-top{display:flex;gap:8px;align-items:center;padding:8px 10px;background:var(--black);color:#fff;flex-wrap:wrap}.ss-top input{background:#2a2d33;border:1px solid #444;color:#fff;max-width:280px;font-weight:600}
.ss-top .btn2{padding:5px 10px;font-size:13px}.ss-st{font-size:12px;color:#aeb4bf;margin-left:auto}
.ss-tb{display:flex;gap:4px;flex-wrap:wrap;align-items:center;padding:6px 8px;background:#f1f3f4;border-bottom:1px solid var(--bd)}
.ss-tb button,.ss-tb select{padding:4px 8px;border:1px solid transparent;background:none;border-radius:3px;font:inherit;font-size:13px;cursor:pointer;width:auto;color:#1a1c20}.ss-tb button:hover{background:#e0e3e6}.ss-tb button.on{background:#d8dce1}
.ss-tb input[type=color]{width:26px;height:24px;padding:0;border:1px solid #c3c9d3;cursor:pointer}.ss-sep{width:1px;height:20px;background:#c9ced6;margin:0 3px}
.ss-fx{display:flex;align-items:center;border-bottom:1px solid var(--bd)}.ss-addr{width:70px;text-align:center;font-size:12px;color:var(--mut);border-right:1px solid var(--bd);padding:5px 0}.ss-fxl{padding:0 8px;color:var(--mut);font-style:italic}
.ss-fx input{border:0;border-radius:0;padding:5px 6px;outline:0}
.ss-find{display:flex;gap:6px;padding:6px 8px;background:#fffbe6;border-bottom:1px solid var(--bd);flex-wrap:wrap}.ss-find input{width:160px;padding:4px 6px}.ss-find button{padding:4px 10px}
.ss-gw{flex:1;display:grid;grid-template:24px 1fr / 46px 1fr;min-height:0}
.ss-corner{background:#f1f3f4;border-right:1px solid #c9ced6;border-bottom:1px solid #c9ced6}
.ss-ch,.ss-rh{overflow:hidden;background:#f1f3f4;position:relative}.ss-ch{border-bottom:1px solid #c9ced6}.ss-rh{border-right:1px solid #c9ced6}
.ss-ch>div,.ss-rh>div{position:relative}.ss-hl{position:absolute;display:flex;align-items:center;justify-content:center;font-size:12px;color:#555;border-right:1px solid #d5d9df;border-bottom:1px solid #d5d9df;box-sizing:border-box;user-select:none;cursor:pointer}
.ss-hl.on{background:#d8dce1;color:#000;font-weight:700}.ss-main{overflow:auto;position:relative;outline:0;-webkit-user-select:none;user-select:none;-webkit-touch-callout:none;-webkit-tap-highlight-color:transparent;touch-action:manipulation}.ss-sz{position:relative}.ss-lay{position:absolute;left:0;top:0}
.ss-c{position:absolute;box-sizing:border-box;border-right:1px solid #e1e4e8;border-bottom:1px solid #e1e4e8;padding:1px 4px;overflow:hidden;display:flex;font:13px Arial,sans-serif;line-height:18px;user-select:none}
.ss-c span{display:block;max-width:100%;overflow:hidden;white-space:nowrap}
.ss-sel{position:absolute;background:rgba(200,16,46,.10);border:1px solid rgba(200,16,46,.55);pointer-events:none;box-sizing:border-box}.ss-act{position:absolute;border:2px solid var(--red);pointer-events:none;box-sizing:border-box}
.ss-in{position:absolute;box-sizing:border-box;border:2px solid var(--red);padding:2px 4px;font:13px Arial,sans-serif;border-radius:0;z-index:5;background:#fff;user-select:text;-webkit-user-select:text}
.ss-tabs{display:flex;gap:2px;align-items:center;padding:4px 8px;background:#f1f3f4;border-top:1px solid var(--bd);overflow-x:auto}
.ss-tab{padding:5px 14px;border:1px solid transparent;border-radius:3px 3px 0 0;cursor:pointer;font-size:13px;white-space:nowrap}.ss-tab.on{background:#fff;border-color:#c9ced6;font-weight:700;color:var(--red)}
.ss-s{position:sticky;height:0;width:0;overflow:visible}.ss-sr{top:0;z-index:3}.ss-sc{left:0;z-index:3}.ss-sk{top:0;left:0;z-index:4}
.ss-c.fz{background:#fff}.ss-c.fzb{border-bottom:2px solid #9aa0a6}.ss-c.fzr{border-right:2px solid #9aa0a6}
.ss-sel,.ss-act{z-index:6}.ss-fh{position:absolute;width:9px;height:9px;background:var(--red);border:1px solid #fff;cursor:crosshair;z-index:7}.ss-fp{position:absolute;border:2px dashed var(--red);z-index:6;pointer-events:none}
.ss-g{display:flex;align-items:center;gap:2px;padding:0 6px;border-right:1px solid #d0d4da;flex-wrap:wrap}
.ss-col{position:relative;display:inline-flex;align-items:center;padding:4px 8px;cursor:pointer;border-radius:3px;font-size:13px}.ss-col:hover{background:#e0e3e6}
.ss-col input{position:absolute;inset:0;opacity:0;width:100%;height:100%;padding:0;cursor:pointer}
.ss-tb select{border:1px solid #c3c9d3;background:#fff;padding:3px 4px}.ss-tb button svg{display:block}.ss-tb button.on{background:#e6d5d9;border-color:#d9a5ae}
.wrap.wide{max-width:none}
@media(pointer:coarse){.ss-fx input{font-size:16px;padding:10px 8px}.ss-addr{padding:10px 0}.ss-in{font-size:16px}.ss-tb button,.ss-tb select{padding:8px 10px}}
.ss-tb{flex-wrap:nowrap;overflow-x:auto;-webkit-overflow-scrolling:touch;scrollbar-width:thin}.ss-tb>*{flex:none}
.ss-top{flex-wrap:nowrap}.ss-top input{flex:1;min-width:0}.ss-top .btn2{flex:none;white-space:nowrap}
.ss-page{min-height:calc(100vh - 190px)}.ss-st2{display:none;margin-left:auto;font-size:11px;color:var(--mut);white-space:nowrap}
@media(max-width:700px){.ss-edit{position:fixed;inset:0;z-index:45;height:100vh;height:100dvh;min-height:0;border:0;border-radius:0}
.hide-sm{display:none}.ss-top{padding:6px 8px;gap:6px}.ss-top .btn2{padding:5px 9px}.ss-st{display:none}.ss-st2{display:block}.ss-tb{padding:4px 6px}.ss-tabs{padding:3px 6px}}`;

/* ---------- editor ---------- */
const DW=100,DH=24,bs=(a,x,n)=>{let lo=1,hi=n;while(lo<hi){const m=(lo+hi+1)>>1;if(a[m]<=x)lo=m;else hi=m-1}return lo};
const FONTS=["Arial","Calibri","Times New Roman","Courier New","Georgia","Verdana","Tahoma","Trebuchet MS"],SIZES=[8,9,10,11,12,14,16,18,20,24,28,36];
const IC={left:'<svg width="16" height="16" viewBox="0 0 16 16"><path d="M2 3h12M2 7h8M2 11h12M2 15h8" stroke="currentColor" stroke-width="1.6" fill="none"/></svg>',center:'<svg width="16" height="16" viewBox="0 0 16 16"><path d="M2 3h12M4 7h8M2 11h12M4 15h8" stroke="currentColor" stroke-width="1.6" fill="none"/></svg>',right:'<svg width="16" height="16" viewBox="0 0 16 16"><path d="M2 3h12M6 7h8M2 11h12M6 15h8" stroke="currentColor" stroke-width="1.6" fill="none"/></svg>',
 top:'<svg width="16" height="16" viewBox="0 0 16 16"><path d="M2 2h12" stroke="currentColor" stroke-width="1.6"/><rect x="5" y="5" width="6" height="8" fill="none" stroke="currentColor" stroke-width="1.4"/></svg>',middle:'<svg width="16" height="16" viewBox="0 0 16 16"><path d="M2 8h2M12 8h2" stroke="currentColor" stroke-width="1.6"/><rect x="5" y="3" width="6" height="10" fill="none" stroke="currentColor" stroke-width="1.4"/></svg>',bottom:'<svg width="16" height="16" viewBox="0 0 16 16"><path d="M2 14h12" stroke="currentColor" stroke-width="1.6"/><rect x="5" y="3" width="6" height="8" fill="none" stroke="currentColor" stroke-width="1.4"/></svg>',
 wrap:'<svg width="16" height="16" viewBox="0 0 16 16"><path d="M2 3h12M2 7h9a3 3 0 010 6H8M2 11h3" stroke="currentColor" stroke-width="1.5" fill="none"/></svg>',merge:'<svg width="16" height="16" viewBox="0 0 16 16"><rect x="2" y="3" width="12" height="10" fill="none" stroke="currentColor" stroke-width="1.4"/><path d="M5 8h6M7 6l-2 2 2 2M9 6l2 2-2 2" stroke="currentColor" stroke-width="1.2" fill="none"/></svg>'};
const parseM=m=>{const q=String(m).match(/^([A-Z]+)(\d+):([A-Z]+)(\d+)$/);return q?{c1:L2C(q[1]),r1:+q[2],c2:L2C(q[3]),r2:+q[4]}:null};
export function createEditor(root,o){
  const S={model:o.model,si:0,r1:1,c1:1,r2:1,c2:1,ar:1,ac:1,er:1,ec:1,clip:null};
  const U=[],R=[];let tp=null,lastPtr="mouse",dirty=false,timer=null,editing=false,colX=[],rowY=[],NR=500,NC=26,calc,drag=null,closed=false,MM={},MC={},F={r:0,c:0};
  root.innerHTML=`<div class="ss-top"><button class="btn2" data-a="back">Back</button><input data-r="name" value="${esc(o.name)}"><button class="btn2" data-a="xlsx"><span class="hide-sm">Download </span>XLSX</button><button class="btn2" data-a="csv"><span class="hide-sm">Export </span>CSV</button><span class="ss-st" data-r="st"></span></div>
<div class="ss-tb">
<div class="ss-g"><button data-a="undo" title="Undo (Ctrl+Z)">Undo</button><button data-a="redo" title="Redo (Ctrl+Y)">Redo</button><button data-a="editcell">Edit cell</button></div>
<div class="ss-g"><select data-r="ff" title="Font" style="width:118px"><option value="">Default font</option>${FONTS.map(f=>`<option style="font-family:'${f}'">${f}</option>`).join("")}</select><select data-r="fs" title="Font size" style="width:56px">${SIZES.map(n=>`<option ${n===11?"selected":""}>${n}</option>`).join("")}</select></div>
<div class="ss-g"><button data-a="b" title="Bold (Ctrl+B)"><b>B</b></button><button data-a="i" title="Italic (Ctrl+I)"><i>I</i></button><button data-a="u" title="Underline (Ctrl+U)"><u>U</u></button>
<label class="ss-col" title="Text color"><span data-r="tcs" style="border-bottom:3px solid #000000">A</span><input type="color" data-r="tc" value="#000000"></label><label class="ss-col" title="Fill color"><span data-r="bgs" style="border-bottom:3px solid #ffff00">Fill</span><input type="color" data-r="bg" value="#ffff00"></label></div>
<div class="ss-g"><button data-a="al-left" title="Align left">${IC.left}</button><button data-a="al-center" title="Align center">${IC.center}</button><button data-a="al-right" title="Align right">${IC.right}</button>
<button data-a="va-top" title="Align top">${IC.top}</button><button data-a="va-middle" title="Align middle">${IC.middle}</button><button data-a="va-bottom" title="Align bottom">${IC.bottom}</button>
<button data-a="wrap" title="Wrap text">${IC.wrap}</button><button data-a="merge" title="Merge / unmerge cells">${IC.merge}</button></div>
<div class="ss-g"><select data-r="bds" title="Borders" style="width:92px"><option value="">Borders</option><option value="all">All borders</option><option value="outer">Outer border</option><option value="top">Top</option><option value="bottom">Bottom</option><option value="left">Left</option><option value="right">Right</option><option value="none">No borders</option></select>
<select data-r="nf" title="Number format" style="width:112px"><option value="General">General</option><option value="0.00">Number 0.00</option><option value="#,##0.00">1,234.50</option><option value="0%">Percent</option><option value="₹#,##0.00">Rupee</option><option value="dd-mm-yyyy">Date</option></select>
<select data-r="frz" title="Freeze" style="width:100px"><option value="">Freeze</option><option value="0,0">No freeze</option><option value="1,0">1 row</option><option value="2,0">2 rows</option><option value="0,1">1 column</option><option value="0,2">2 columns</option><option value="1,1">1 row + 1 column</option><option value="cur-r">Up to current row</option><option value="cur-c">Up to current column</option></select><button data-a="clr">Clear format</button></div>
<div class="ss-g"><button data-a="addr">Insert row</button><button data-a="delr">Delete row</button><button data-a="addc">Insert column</button><button data-a="delc">Delete column</button></div>
<div class="ss-g" style="border:0"><button data-a="fdown">Fill down</button><button data-a="fright">Fill right</button><button data-a="find">Find / Replace</button></div></div>
<div class="ss-find" data-r="findbar" hidden><input data-r="fq" placeholder="Find"><input data-r="fr" placeholder="Replace with"><button class="btn2" data-a="fnext">Find next</button><button class="btn2" data-a="frep">Replace</button><button class="btn2" data-a="frall">Replace all</button><span data-r="fmsg" style="font-size:12px;color:var(--mut)"></span></div>
<div class="ss-fx"><div class="ss-addr" data-r="addr">A1</div><span class="ss-fxl">fx</span><input data-r="fbar" style="flex:1" placeholder="Tap here to type in the selected cell" inputmode="text" enterkeyhint="done" autocomplete="off" autocapitalize="off" spellcheck="false"></div>
<div class="ss-gw"><div class="ss-corner"></div><div class="ss-ch" data-r="ch"><div data-r="chi"></div></div><div class="ss-rh" data-r="rh"><div data-r="rhi"></div></div>
<div class="ss-main" data-r="main" tabindex="0"><div class="ss-sz" data-r="sz"><div class="ss-lay" data-r="lay"></div><div class="ss-s ss-sr" data-r="sr"></div><div class="ss-s ss-sc" data-r="sc"></div><div class="ss-s ss-sk" data-r="sk"></div><div class="ss-sel" data-r="sel"></div><div class="ss-fp" data-r="fp" hidden></div><div class="ss-act" data-r="act"></div><div class="ss-fh" data-r="fh"></div><input class="ss-in" data-r="in" hidden inputmode="text" enterkeyhint="done" autocomplete="off" autocapitalize="off" spellcheck="false"></div></div></div>
<div class="ss-tabs" data-r="tabs"></div>`;
  const q=n=>root.querySelector(`[data-r="${n}"]`),main=q("main"),sz=q("sz"),lay=q("lay"),sr=q("sr"),sc=q("sc"),sk=q("sk"),sel=q("sel"),act=q("act"),fh=q("fh"),fp=q("fp"),inp=q("in"),fbar=q("fbar"),chi=q("chi"),rhi=q("rhi"),ch=q("ch"),rh=q("rh");
  const cur=()=>S.model.sheets[S.si],K=(r,c)=>r+","+c;
  const recalc=()=>{calc=makeCalc(S.model)};recalc();
  let lastSt="";const setSt=t=>{lastSt=t;q("st").textContent=t;const s2=q("st2");if(s2)s2.textContent=t};
  const master=(r,c)=>MC[K(r,c)]||[r,c];
  const nr=()=>({r1:Math.min(S.r1,S.r2),r2:Math.max(S.r1,S.r2),c1:Math.min(S.c1,S.c2),c2:Math.max(S.c1,S.c2)});

  /* layout */
  function layout(){const sh=cur();let mr=0,mc=0;for(const k in sh.cells){const i=k.indexOf(","),r=+k.slice(0,i),c=+k.slice(i+1);if(r>mr)mr=r;if(c>mc)mc=c}
    NR=Math.max(500,mr+100);NC=Math.max(26,mc+6);colX=[0,0];rowY=[0,0];
    for(let j=1;j<=NC+1;j++)colX[j+1]=colX[j]+(sh.colW[j]||DW);for(let i=1;i<=NR+1;i++)rowY[i+1]=rowY[i]+(sh.rowH[i]||DH);
    MM={};MC={};for(const m of sh.merges||[]){const p=parseM(m);if(!p)continue;MM[K(p.r1,p.c1)]={r2:p.r2,c2:p.c2};for(let r=p.r1;r<=p.r2;r++)for(let c=p.c1;c<=p.c2;c++)if(r!==p.r1||c!==p.c1)MC[K(r,c)]=[p.r1,p.c1]}
    F=sh.freeze||{r:0,c:0};F={r:F.r||0,c:F.c||0};
    sz.style.width=colX[NC+1]+"px";sz.style.height=rowY[NR+1]+"px";chi.style.width=colX[NC+1]+"px";rhi.style.height=rowY[NR+1]+"px"}

  /* cell html */
  const raw=(r,c)=>{const cl=cur().cells[K(r,c)];if(!cl)return "";if(cl.f!=null)return "="+cl.f;return cl.v==null?"":String(cl.v)};
  function cellDiv(r,c,cls){
    const sh=cur(),cl=sh.cells[K(r,c)],s=(cl&&cl.s)||{},mg=MM[K(r,c)];let txt="",val=null;
    if(cl){val=calc.get(sh,r,c);txt=fmt(val,s.nf)}
    const w=colX[(mg?mg.c2:c)+1]-colX[c],h=rowY[(mg?mg.r2:r)+1]-rowY[r],ha=s.al||(typeof val==="number"?"right":isErr(val)?"center":"left");
    const jc={left:"flex-start",center:"center",right:"flex-end",justify:"flex-start"}[ha]||"flex-start",ai={top:"flex-start",middle:"center",bottom:"flex-end"}[s.va]||"flex-end";
    let st=`left:${colX[c]}px;top:${rowY[r]}px;width:${w}px;height:${h}px;justify-content:${jc};align-items:${ai};`;
    if(s.b)st+="font-weight:700;";if(s.i)st+="font-style:italic;";if(s.u)st+="text-decoration:underline;";if(s.fs)st+="font-size:"+Math.round(s.fs*1.333)+"px;";
    if(s.ff)st+="font-family:'"+String(s.ff).replace(/['"]/g,"")+"',Arial,sans-serif;";if(s.c)st+="color:"+s.c+";";if(s.bg)st+="background:"+s.bg+";";
    if(s.bd){const N={t:"top",b:"bottom",l:"left",r:"right"};for(const k in s.bd)st+="border-"+N[k]+":"+(/medium|thick/.test(s.bd[k][0])?2:1)+"px solid "+s.bd[k][1]+";"}
    return `<div class="ss-c ${cls||""}" style="${st}"><span style="text-align:${ha};${s.wr?"white-space:pre-wrap;word-break:break-word;":""}">${esc(txt)}</span></div>`}

  /* paint */
  function paint(){
    const sh=cur(),sx=main.scrollLeft,sy=main.scrollTop,vw=main.clientWidth||900,vh=main.clientHeight||500;
    const c0=Math.max(1,bs(colX,sx,NC)-1),c1=Math.min(NC,bs(colX,sx+vw,NC)+1),r0=Math.max(1,bs(rowY,sy,NR)-1),r1=Math.min(NR,bs(rowY,sy+vh,NR)+1);
    let h="",done={};
    for(let r=r0;r<=r1;r++)for(let c=c0;c<=c1;c++){const k=K(r,c);if(MC[k])continue;h+=cellDiv(r,c);if(MM[k])done[k]=1}
    for(const k in MM){if(done[k])continue;const [r,c]=k.split(",").map(Number),m=MM[k];if(m.r2>=r0&&r<=r1&&m.c2>=c0&&c<=c1)h+=cellDiv(r,c)}
    lay.innerHTML=h;
    const fz=(r,c)=>"fz"+(r===F.r?" fzb":"")+(c===F.c?" fzr":"");let a="",b="",d="";
    if(F.r)for(let r=1;r<=F.r;r++)for(let c=c0;c<=c1;c++)if(!MC[K(r,c)])a+=cellDiv(r,c,fz(r,c));
    if(F.c)for(let c=1;c<=F.c;c++)for(let r=r0;r<=r1;r++)if(!MC[K(r,c)])b+=cellDiv(r,c,fz(r,c));
    if(F.r&&F.c)for(let r=1;r<=F.r;r++)for(let c=1;c<=F.c;c++)if(!MC[K(r,c)])d+=cellDiv(r,c,fz(r,c));
    sr.innerHTML=a;sc.innerHTML=b;sk.innerHTML=d;
    const n=nr();let hc="",hr="";
    const cols=[];for(let c=1;c<=F.c;c++)cols.push(c);for(let c=Math.max(c0,F.c+1);c<=c1;c++)cols.push(c);
    const rows=[];for(let r=1;r<=F.r;r++)rows.push(r);for(let r=Math.max(r0,F.r+1);r<=r1;r++)rows.push(r);
    cols.forEach(c=>{hc+=`<div class="ss-hl${c>=n.c1&&c<=n.c2?" on":""}" data-col="${c}" style="left:${colX[c]+(c<=F.c?sx:0)}px;width:${colX[c+1]-colX[c]}px;height:24px${c<=F.c?";z-index:2;background:#e8eaed":""}">${C2L(c)}</div>`});
    rows.forEach(r=>{hr+=`<div class="ss-hl${r>=n.r1&&r<=n.r2?" on":""}" data-row="${r}" style="top:${rowY[r]+(r<=F.r?sy:0)}px;height:${rowY[r+1]-rowY[r]}px;width:46px${r<=F.r?";z-index:2;background:#e8eaed":""}">${r}</div>`});
    chi.innerHTML=hc;rhi.innerHTML=hr;ch.scrollLeft=sx;rh.scrollTop=sy;
    Object.assign(sel.style,{left:colX[n.c1]+"px",top:rowY[n.r1]+"px",width:colX[n.c2+1]-colX[n.c1]+"px",height:rowY[n.r2+1]-rowY[n.r1]+"px"});
    const am=MM[K(S.ar,S.ac)],ae=am?am.c2:S.ac,ar2=am?am.r2:S.ar;
    Object.assign(act.style,{left:colX[S.ac]+"px",top:rowY[S.ar]+"px",width:colX[ae+1]-colX[S.ac]+"px",height:rowY[ar2+1]-rowY[S.ar]+"px"});
    Object.assign(fh.style,{left:colX[n.c2+1]-5+"px",top:rowY[n.r2+1]-5+"px"});
    q("addr").textContent=C2L(S.ac)+S.ar;if(!editing&&document.activeElement!==fbar)fbar.value=raw(S.ar,S.ac);syncTb()}
  const redraw=()=>{layout();paint()};
  main.addEventListener("scroll",paint);

  /* selection */
  function select(r,c,extend,noReveal){r=Math.max(1,Math.min(NR,r));c=Math.max(1,Math.min(NC,c));
    if(!extend){const m=master(r,c);r=m[0];c=m[1]}
    if(extend){S.er=r;S.ec=c;S.r1=S.ar;S.c1=S.ac;S.r2=r;S.c2=c}else{S.ar=S.er=S.r1=S.r2=r;S.ac=S.ec=S.c1=S.c2=c;const m=MM[K(r,c)];if(m){S.r2=m.r2;S.c2=m.c2}}
    if(!noReveal)reveal(S.er,S.ec);paint()}
  function reveal(r,c){const sx=main.scrollLeft,sy=main.scrollTop,vw=main.clientWidth,vh=main.clientHeight;if(!vw)return;const fw=colX[F.c+1],fhh=rowY[F.r+1];
    if(c>F.c){if(colX[c]<sx+fw)main.scrollLeft=colX[c]-fw;else if(colX[c+1]>sx+vw)main.scrollLeft=colX[c+1]-vw}
    if(r>F.r){if(rowY[r]<sy+fhh)main.scrollTop=rowY[r]-fhh;else if(rowY[r+1]>sy+vh)main.scrollTop=rowY[r+1]-vh}}
  function cellAt(e){const b=main.getBoundingClientRect(),vx=e.clientX-b.left,vy=e.clientY-b.top,fw=F.c?colX[F.c+1]:0,fhh=F.r?rowY[F.r+1]:0;
    const x=vx<fw?vx:vx+main.scrollLeft,y=vy<fhh?vy:vy+main.scrollTop;return master(bs(rowY,y,NR),bs(colX,x,NC)).concat([])}
  const selKeys=()=>{const n=nr(),k=[];for(let r=n.r1;r<=n.r2;r++)for(let x=n.c1;x<=n.c2;x++)k.push(K(r,x));return k};
  // Touch: a short tap selects the cell AND opens the keyboard. It is handled on touchend and the default tap is cancelled,
  // otherwise the browser moves focus to the grid right after we focus the editor and the keyboard closes again.
  const HAS_TOUCH=typeof window!=="undefined"&&("ontouchstart" in window||(typeof navigator!=="undefined"&&navigator.maxTouchPoints>0));
  const tapCell=(x,y)=>{if(editing)commit(inp.value);const [r,c]=cellAt({clientX:x,clientY:y});select(r,c,false,true);startEdit()};
  main.addEventListener("pointerdown",e=>{lastPtr=e.pointerType||"mouse";tp=!HAS_TOUCH&&lastPtr==="touch"&&e.target!==inp?{x:e.clientX,y:e.clientY,t:Date.now()}:null});
  main.addEventListener("pointercancel",()=>{tp=null});
  main.addEventListener("pointerup",e=>{if(HAS_TOUCH||lastPtr!=="touch"||!tp)return;const m=Math.abs(e.clientX-tp.x)+Math.abs(e.clientY-tp.y),d=Date.now()-tp.t;tp=null;if(m>12||d>700||e.target===inp)return;tapCell(e.clientX,e.clientY)});
  let tt=null;
  main.addEventListener("touchstart",e=>{if(e.target===inp||e.target===fh||!e.touches||e.touches.length!==1){tt=null;return}lastPtr="touch";const t=e.touches[0];tt={x:t.clientX,y:t.clientY,t:Date.now()}},{passive:true});
  main.addEventListener("touchmove",e=>{if(!tt||!e.touches||!e.touches[0])return;if(Math.abs(e.touches[0].clientX-tt.x)+Math.abs(e.touches[0].clientY-tt.y)>12)tt=null},{passive:true});
  main.addEventListener("touchend",e=>{if(!tt)return;const g=tt;tt=null;if(Date.now()-g.t>700)return;const t=e.changedTouches&&e.changedTouches[0];if(!t)return;e.preventDefault();tapCell(t.clientX,t.clientY)});
  main.addEventListener("touchcancel",()=>{tt=null});
  main.addEventListener("mousedown",e=>{if(e.target===inp)return;if(lastPtr==="touch"){e.preventDefault();return}
    if(e.target===fh){drag={t:"fill"};e.preventDefault();return}
    const was=editing;if(editing)commit(inp.value);const [r,c]=cellAt(e);
    select(r,c,e.shiftKey,true);drag=true;main.focus({preventScroll:true});e.preventDefault()});
  main.addEventListener("dblclick",e=>{const [r,c]=cellAt(e);select(r,c,false,true);startEdit()});
  const onMove=e=>{if(!drag||lastPtr==="touch")return;
    if(drag.t){if(drag.t==="fill"){const [r,c]=cellAt(e);drag.to=[r,c];const n=nr(),rr=Math.max(r,n.r2),cc=Math.max(c,n.c2);fp.hidden=false;Object.assign(fp.style,{left:colX[Math.min(n.c1,c)]+"px",top:rowY[Math.min(n.r1,r)]+"px",width:colX[Math.max(n.c2,c)+1]-colX[Math.min(n.c1,c)]+"px",height:rowY[Math.max(n.r2,r)+1]-rowY[Math.min(n.r1,r)]+"px"});return}
      const sh=cur();if(drag.t==="c")sh.colW[drag.i]=Math.max(30,drag.w+e.clientX-drag.x);else sh.rowH[drag.i]=Math.max(16,drag.w+e.clientY-drag.y);redraw();return}
    const [r,c]=cellAt(e);S.er=r;S.ec=c;S.r1=S.ar;S.c1=S.ac;S.r2=r;S.c2=c;paint()};
  const onUp=()=>{if(drag&&drag.t==="fill"){fp.hidden=true;if(drag.to)fillTo(drag.to[0],drag.to[1])}else if(drag&&drag.t)changed();drag=null};
  document.addEventListener("mousemove",onMove);document.addEventListener("mouseup",onUp);document.addEventListener("pointerup",onUp);document.addEventListener("pointercancel",onUp);
  root.addEventListener("mousedown",e=>{const h=e.target.closest("[data-col],[data-row]");if(!h)return;e.preventDefault();const sh=cur();
    if(h.dataset.col){const c=+h.dataset.col,rect=h.getBoundingClientRect();if(rect.width&&e.clientX>rect.right-5){drag={t:"c",i:c,x:e.clientX,w:colX[c+1]-colX[c]};return}S.ar=S.er=1;S.ac=S.ec=c;S.r1=1;S.r2=NR;S.c1=S.c2=c;paint()}
    else{const r=+h.dataset.row,rect=h.getBoundingClientRect();if(rect.height&&e.clientY>rect.bottom-5){drag={t:"r",i:r,y:e.clientY,w:rowY[r+1]-rowY[r]};return}S.ar=S.er=r;S.ac=S.ec=1;S.r1=S.r2=r;S.c1=1;S.c2=NC;paint()}main.focus({preventScroll:true})});

  /* editing */
  function parseInput(t){if(t==="")return{v:null};if(t[0]==="="&&t.length>1)return{v:null,f:t.slice(1)};
    if(/^[-+]?\d+(\.\d+)?$/.test(t))return{v:Number(t)};if(/^[-+]?\d+(\.\d+)?%$/.test(t))return{v:Number(t.slice(0,-1))/100,nf:"0%"};
    if(/^(true|false)$/i.test(t))return{v:t.toLowerCase()==="true"};return{v:t}}
  function setRaw(sh,r,c,t){const k=K(r,c),old=sh.cells[k],p=parseInput(t),s=old&&old.s?Object.assign({},old.s):undefined;let st=s;
    if(p.nf&&!(s&&s.nf)){st=s||{};st.nf=p.nf}
    if(p.v==null&&p.f==null&&!st){delete sh.cells[k];return}const cl={v:p.v};if(p.f!=null)cl.f=p.f;if(st)cl.s=st;sh.cells[k]=cl}
  function startEdit(init){const r=S.ar,c=S.ac,m=MM[K(r,c)];editing=true;const sx=c<=F.c?main.scrollLeft:0,sy=r<=F.r?main.scrollTop:0;
    Object.assign(inp.style,{left:colX[c]+sx+"px",top:rowY[r]+sy+"px",minWidth:colX[(m?m.c2:c)+1]-colX[c]+"px",height:rowY[(m?m.r2:r)+1]-rowY[r]+"px"});
    inp.hidden=false;inp.value=init!=null?init:raw(r,c);inp.focus({preventScroll:true});
    if(init==null){if(lastPtr==="touch"){const n=inp.value.length;inp.setSelectionRange(n,n)}else inp.select()}}
  function commit(t,dr,dc){if(!editing)return;editing=false;inp.hidden=true;const r=S.ar,c=S.ac;if(t!==raw(r,c))mutate(sh=>setRaw(sh,r,c,t),[K(r,c)]);main.focus({preventScroll:true});if(dr||dc)select(r+(dr||0),c+(dc||0),false);else paint()}
  const cancel=()=>{editing=false;inp.hidden=true;main.focus({preventScroll:true});paint()};
  inp.addEventListener("blur",()=>{setTimeout(()=>{if(editing&&document.hasFocus()&&document.activeElement!==inp)commit(inp.value,0,0)},300)});
  inp.addEventListener("keydown",e=>{if(e.key==="Enter"||e.keyCode===13){commit(inp.value,e.shiftKey?-1:1,0);e.preventDefault()}else if(e.key==="Tab"){commit(inp.value,0,e.shiftKey?-1:1);e.preventDefault()}else if(e.key==="Escape")cancel();e.stopPropagation()});
  inp.addEventListener("input",()=>{fbar.value=inp.value});
  // Formula bar: a normal input, so the phone keyboard always opens when you tap it. Whatever you type is saved to the selected cell.
  function commitBar(){const t=fbar.value,r=S.ar,c=S.ac;if(t!==raw(r,c))mutate(sh=>setRaw(sh,r,c,t),[K(r,c)])}
  fbar.addEventListener("focus",()=>{if(editing)commit(inp.value)});
  fbar.addEventListener("blur",()=>{commitBar();paint()});
  fbar.addEventListener("keydown",e=>{if(e.key==="Enter"||e.keyCode===13){commitBar();select(S.ar+1,S.ac,false);main.focus({preventScroll:true});e.preventDefault()}else if(e.key==="Escape"){fbar.value=raw(S.ar,S.ac);main.focus({preventScroll:true})}});

  /* change tracking, undo / redo, autosave */
  const clone=x=>x===undefined?undefined:JSON.parse(JSON.stringify(x));
  function mutate(fn,keys){const sh=cur(),pre=keys?keys.map(k=>[k,clone(sh.cells[k])]):JSON.stringify(S.model);fn(sh);
    const post=keys?keys.map(k=>[k,clone(sh.cells[k])]):JSON.stringify(S.model);U.push({si:S.si,k:!!keys,b:pre,a:post});if(U.length>100)U.shift();R.length=0;recalc();if(keys)paint();else redraw();changed()}
  function restore(en,which){const d=which==="b"?en.b:en.a;if(en.k){const sh=S.model.sheets[en.si];d.forEach(([k,v])=>{if(v===undefined)delete sh.cells[k];else sh.cells[k]=clone(v)})}else{S.model=JSON.parse(d);if(S.si>=S.model.sheets.length)S.si=0}recalc();renderTabs();redraw();changed()}
  const undo=()=>{const e=U.pop();if(e){R.push(e);restore(e,"b")}},redo=()=>{const e=R.pop();if(e){U.push(e);restore(e,"a")}};
  function changed(){if(closed)return;dirty=true;setSt("Unsaved changes");clearTimeout(timer);timer=setTimeout(save,1500)}
  async function save(){if(!dirty)return;clearTimeout(timer);dirty=false;setSt("Saving...");try{await o.onSave(S.model);setSt("Saved "+new Date().toLocaleTimeString([], {hour:"2-digit",minute:"2-digit"}))}catch(e){dirty=true;setSt("Save failed: "+e.message);timer=setTimeout(save,6000)}}
  const flush=async()=>{if(dirty)await save()};

  /* clipboard */
  const gridText=()=>{const n=nr(),sh=cur(),rows=[],cells=[];
    for(let r=n.r1;r<=n.r2;r++){const line=[],cl=[];for(let x=n.c1;x<=n.c2;x++){const cc=sh.cells[K(r,x)];line.push(cc?fmt(calc.get(sh,r,x),cc.s&&cc.s.nf):"");cl.push(cc?clone(cc):null)}rows.push(line.join("\t"));cells.push(cl)}
    return{txt:rows.join("\n"),cells,r:n.r1,c:n.c1}};
  const setClip=(g,e)=>{S.clip=g;e.clipboardData.setData("text/plain",g.txt);e.preventDefault()};
  main.addEventListener("copy",e=>setClip(gridText(),e));
  main.addEventListener("cut",e=>{setClip(gridText(),e);clearSel()});
  main.addEventListener("paste",e=>{const t=e.clipboardData.getData("text/plain");e.preventDefault();pasteText(t)});
  function pasteText(t){let grid;const internal=S.clip&&S.clip.txt===t;if(internal)grid=S.clip.cells;else{const rows=t.replace(/\r/g,"").replace(/\n$/,"").split("\n");grid=rows.map(l=>l.split("\t"))}
    const n=nr(),r0=n.r1,c0=n.c1,keys=[],dr=internal?r0-S.clip.r:0,dc=internal?c0-S.clip.c:0;grid.forEach((row,i)=>row.forEach((_,j)=>keys.push(K(r0+i,c0+j))));
    mutate(sh=>{grid.forEach((row,i)=>row.forEach((x,j)=>{const r=r0+i,c=c0+j,k=K(r,c);if(internal){if(x){const cl=clone(x);if(cl.f!=null)cl.f=moveFormula(cl.f,dr,dc);sh.cells[k]=cl}else delete sh.cells[k]}else setRaw(sh,r,c,String(x))}))},keys);
    S.r2=Math.min(NR,r0+grid.length-1);S.c2=Math.min(NC,c0+Math.max(...grid.map(r=>r.length))-1);paint()}
  const clearSel=()=>{const keys=selKeys();mutate(sh=>keys.forEach(k=>{const cl=sh.cells[k];if(!cl)return;if(cl.s){cl.v=null;delete cl.f}else delete sh.cells[k]}),keys)};

  /* formatting */
  function style(fn){const keys=selKeys();mutate(sh=>keys.forEach(k=>{const [r,c]=k.split(",").map(Number),cl=sh.cells[k]||(sh.cells[k]={v:null});cl.s=cl.s||{};fn(cl.s,r,c);if(!Object.keys(cl.s).length)delete cl.s;if(cl.v==null&&cl.f==null&&!cl.s)delete sh.cells[k]}),keys)}
  const aS=()=>{const c=cur().cells[K(S.ar,S.ac)];return(c&&c.s)||{}};
  const tog=p=>{const on=!aS()[p];style(s=>{if(on)s[p]=1;else delete s[p]})};
  function fitRows(){const n=nr(),sh=cur();let ch=false;for(let r=n.r1;r<=n.r2;r++){let need=DH;
      for(const k in sh.cells){const i=k.indexOf(",");if(+k.slice(0,i)!==r)continue;const cl=sh.cells[k],s=cl.s||{};if(!s.wr)continue;const c=+k.slice(i+1),px=(s.fs||11)*1.333,w=Math.max(20,(colX[c+1]-colX[c])-10),t=fmt(calc.get(sh,r,c),s.nf);
        let lines=0;String(t).split("\n").forEach(p=>{lines+=Math.max(1,Math.ceil(p.length*px*0.55/w))});need=Math.max(need,Math.round(lines*px*1.35+6))}
      if(need>(sh.rowH[r]||DH)){sh.rowH[r]=need;ch=true}}return ch}
  function doWrap(){const on=!aS().wr;style(s=>{if(on)s.wr=1;else delete s.wr});if(on){const sh=cur(),before=JSON.stringify(sh.rowH);fitRows();if(JSON.stringify(sh.rowH)!==before){changed();redraw()}}}
  function doMerge(){const n=nr(),hit=(cur().merges||[]).filter(m=>{const p=parseM(m);return p&&!(p.r2<n.r1||p.r1>n.r2||p.c2<n.c1||p.c1>n.c2)});
    if(!hit.length&&n.r1===n.r2&&n.c1===n.c2)return;
    mutate(sh=>{sh.merges=(sh.merges||[]).filter(m=>!hit.includes(m));
      if(!hit.length){sh.merges.push(C2L(n.c1)+n.r1+":"+C2L(n.c2)+n.r2);for(let r=n.r1;r<=n.r2;r++)for(let c=n.c1;c<=n.c2;c++)if(r!==n.r1||c!==n.c1){const k=K(r,c);if(sh.cells[k]){if(sh.cells[k].s&&0)sh.cells[k].v=null;delete sh.cells[k]}}}});
    select(n.r1,n.c1,false,true)}
  function doBorders(kind){const n=nr(),X=["thin","#000000"];if(!kind)return;
    style((s,r,c)=>{if(kind==="none"){delete s.bd;return}s.bd=s.bd||{};
      if(kind==="all"){s.bd.t=s.bd.b=s.bd.l=s.bd.r=X}
      else{if((kind==="outer"||kind==="top")&&r===n.r1)s.bd.t=X;if((kind==="outer"||kind==="bottom")&&r===n.r2)s.bd.b=X;if((kind==="outer"||kind==="left")&&c===n.c1)s.bd.l=X;if((kind==="outer"||kind==="right")&&c===n.c2)s.bd.r=X}
      if(!Object.keys(s.bd).length)delete s.bd})}
  function setFreeze(v){let r=0,c=0;if(v==="cur-r"){r=S.ar}else if(v==="cur-c"){c=S.ac}else{[r,c]=v.split(",").map(Number)}
    mutate(sh=>{if(r||c)sh.freeze={r,c};else delete sh.freeze});main.scrollTop=0;main.scrollLeft=0;paint()}
  function fillTo(tr,tc){const n=nr(),h=n.r2-n.r1+1,w=n.c2-n.c1+1,dd=tr>n.r2?tr-n.r2:tr<n.r1?tr-n.r1:0,dc=tc>n.c2?tc-n.c2:tc<n.c1?tc-n.c1:0;if(!dd&&!dc)return;
    const vert=Math.abs(dd)>=Math.abs(dc),keys=[],tg=[];
    if(vert){const rs=[];if(dd>0)for(let r=n.r2+1;r<=n.r2+dd;r++)rs.push(r);else for(let r=n.r1-1;r>=n.r1+dd;r--)rs.push(r);
      for(const r of rs)for(let c=n.c1;c<=n.c2;c++){const sr0=n.r1+(((r-n.r1)%h)+h)%h;tg.push([r,c,sr0,c]);keys.push(K(r,c))}}
    else{const cs=[];if(dc>0)for(let c=n.c2+1;c<=n.c2+dc;c++)cs.push(c);else for(let c=n.c1-1;c>=n.c1+dc;c--)cs.push(c);
      for(const c of cs)for(let r=n.r1;r<=n.r2;r++){const sc0=n.c1+(((c-n.c1)%w)+w)%w;tg.push([r,c,r,sc0]);keys.push(K(r,c))}}
    const sh0=cur();
    const step=(line)=>{const v=line.map(k=>{const c=sh0.cells[k];return c&&c.f==null&&typeof c.v==="number"?c.v:null});if(v.length<2||v.some(x=>x==null))return null;const d=v[1]-v[0];return v.every((x,i)=>Math.abs(x-v[0]-d*i)<1e-9)?{v0:v[0],d}:null};
    mutate(sh=>{for(const [r,c,r2,c2] of tg){const src=sh.cells[K(r2,c2)],k=K(r,c);if(!src){delete sh.cells[k];continue}const cl=clone(src);
        if(cl.f!=null)cl.f=moveFormula(cl.f,r-r2,c-c2);
        else if(typeof cl.v==="number"){const line=[];if(vert)for(let x=n.r1;x<=n.r2;x++)line.push(K(x,c));else for(let x=n.c1;x<=n.c2;x++)line.push(K(r,x));const st=step(line);if(st)cl.v=st.v0+st.d*(vert?r-n.r1:c-n.c1)}
        sh.cells[k]=cl}},keys);
    S.r1=Math.min(n.r1,tr);S.r2=Math.max(n.r2,tr);S.c1=Math.min(n.c1,tc);S.c2=Math.max(n.c2,tc);if(vert){S.c1=n.c1;S.c2=n.c2}else{S.r1=n.r1;S.r2=n.r2}paint()}
  function fillSel(n,d){const keys=[],sh0=cur();mutate(sh=>{if(d==="down"){for(let c=n.c1;c<=n.c2;c++){const src=sh0.cells[K(n.r1,c)];for(let r=n.r1+1;r<=n.r2;r++){const k=K(r,c);if(!src){delete sh.cells[k];continue}const cl=clone(src);if(cl.f!=null)cl.f=moveFormula(cl.f,r-n.r1,0);sh.cells[k]=cl}}}
      else{for(let r=n.r1;r<=n.r2;r++){const src=sh0.cells[K(r,n.c1)];for(let c=n.c1+1;c<=n.c2;c++){const k=K(r,c);if(!src){delete sh.cells[k];continue}const cl=clone(src);if(cl.f!=null)cl.f=moveFormula(cl.f,0,c-n.c1);sh.cells[k]=cl}}}},selKeys())}

  /* rows / columns / sheets */
  function structural(axis,at,n,del){const tgt=cur().name;mutate(sh=>{
    for(const s2 of S.model.sheets)for(const k in s2.cells){const cl=s2.cells[k];if(cl.f!=null)cl.f=shiftFormula(cl.f,s2.name,tgt,axis,at,n,del)}
    const nc={};for(const k in sh.cells){const [r,c]=k.split(",").map(Number);let v=axis==="r"?r:c;if(del){if(v>=at&&v<at+n)continue;if(v>=at+n)v-=n}else if(v>=at)v+=n;nc[(axis==="r"?v:r)+","+(axis==="c"?v:c)]=sh.cells[k]}sh.cells=nc;
    const sizes=axis==="r"?sh.rowH:sh.colW,ns={};for(const k in sizes){let v=+k;if(del){if(v>=at&&v<at+n)continue;if(v>=at+n)v-=n}else if(v>=at)v+=n;ns[v]=sizes[k]}if(axis==="r")sh.rowH=ns;else sh.colW=ns;
    sh.merges=(sh.merges||[]).map(m=>shiftFormula(m,sh.name,tgt,axis,at,n,del)).filter(m=>!/#REF!/.test(m))});}
  function renderTabs(){const t=q("tabs");t.innerHTML=S.model.sheets.map((s,i)=>`<div class="ss-tab${i===S.si?" on":""}" data-tab="${i}">${esc(s.name)}</div>`).join("")+`<button class="btn2 sm" data-a="addsheet">+ Add sheet</button><button class="btn2 sm" data-a="rensheet">Rename</button><button class="btn2 sm" data-a="delsheet">Delete sheet</button><span class="ss-st2" data-r="st2">${esc(lastSt)}</span>`}
  function gotoSheet(i){S.si=i;S.ar=S.er=S.r1=S.r2=1;S.ac=S.ec=S.c1=S.c2=1;main.scrollLeft=0;main.scrollTop=0;renderTabs();redraw()}
  function syncTb(){const s=aS(),on=(a,v)=>{const b=root.querySelector(`[data-a="${a}"]`);if(b)b.classList.toggle("on",!!v)};
    on("b",s.b);on("i",s.i);on("u",s.u);on("wrap",s.wr);on("al-left",s.al==="left");on("al-center",s.al==="center");on("al-right",s.al==="right");on("va-top",s.va==="top");on("va-middle",s.va==="middle");on("va-bottom",s.va==="bottom");
    on("merge",!!MM[K(S.ar,S.ac)]);const f=q("ff"),z=q("fs"),n=q("nf");if(f.value!==(s.ff||""))f.value=s.ff||"";if(z.value!=String(s.fs||11))z.value=String(s.fs||11);if(n.value!==(s.nf||"General"))n.value=[...n.options].some(o=>o.value===(s.nf||"General"))?(s.nf||"General"):"General";
    q("tcs").style.borderBottomColor=s.c||"#000000";q("bgs").style.borderBottomColor=s.bg||"#ffffff"}

  /* find / replace */
  function find(from){const t=q("fq").value.toLowerCase();if(!t)return null;const sh=cur(),list=Object.keys(sh.cells).map(k=>k.split(",").map(Number)).sort((a,b)=>a[0]-b[0]||a[1]-b[1]);
    const after=list.filter(p=>p[0]>S.ar||(p[0]===S.ar&&p[1]>(from?S.ac:S.ac-1)));return after.concat(list).find(p=>raw(p[0],p[1]).toLowerCase().includes(t))}
  const esr=s=>s.replace(/[.*+?^${}()|[\]\\]/g,"\\$&");

  /* toolbar + keyboard */
  root.addEventListener("click",e=>{const b=e.target.closest("[data-a],[data-tab]");if(!b)return;if(b.dataset.tab!=null){if(editing)commit(inp.value);gotoSheet(+b.dataset.tab);return}
    const a=b.dataset.a;if(document.activeElement===fbar)commitBar();if(editing&&!["back"].includes(a))commit(inp.value);
    if(a==="editcell"){startEdit();return}if(a==="back"){flush().then(()=>o.onClose());return}if(a==="xlsx"||a==="csv"){flush().then(()=>o.onDownload(a,S.model,S.si));return}
    if(a==="undo")undo();else if(a==="redo")redo();else if(a==="b"||a==="i"||a==="u")tog(a);
    else if(a.startsWith("al-")){const v=a.slice(3);style(s=>{s.al=v})}else if(a.startsWith("va-")){const v=a.slice(3);style(s=>{s.va=v})}
    else if(a==="wrap")doWrap();else if(a==="merge")doMerge();else if(a==="clr")style(s=>{for(const k of Object.keys(s))delete s[k]});
    else if(a==="fdown")fillSel(nr(),"down");else if(a==="fright")fillSel(nr(),"right");
    else if(a==="addr")structural("r",nr().r1,nr().r2-nr().r1+1,false);else if(a==="delr")structural("r",nr().r1,nr().r2-nr().r1+1,true);
    else if(a==="addc")structural("c",nr().c1,nr().c2-nr().c1+1,false);else if(a==="delc")structural("c",nr().c1,nr().c2-nr().c1+1,true);
    else if(a==="addsheet"){let n=S.model.sheets.length+1,nm="Sheet"+n;while(S.model.sheets.some(s=>s.name===nm))nm="Sheet"+(++n);S.model.sheets.push(blankSheet(nm));recalc();gotoSheet(S.model.sheets.length-1);changed()}
    else if(a==="rensheet"){const nm=(prompt("Sheet name",cur().name)||"").trim().slice(0,31);if(nm&&!S.model.sheets.some((s,i)=>i!==S.si&&s.name.toLowerCase()===nm.toLowerCase())){const old=cur().name;mutate(()=>{cur().name=nm;for(const s2 of S.model.sheets)for(const k in s2.cells){const cl=s2.cells[k];if(cl.f!=null)cl.f=cl.f.replace(new RegExp("(^|[^\\w'])(?:'"+esr(old)+"'|"+esr(old)+")!","gi"),(m,p)=>p+(/\s/.test(nm)?"'"+nm+"'":nm)+"!")}});renderTabs()}}
    else if(a==="delsheet"){if(S.model.sheets.length<2){alert("A spreadsheet needs at least one sheet.");return}if(confirm('Delete sheet "'+cur().name+'"?')){mutate(()=>{S.model.sheets.splice(S.si,1)});S.si=Math.max(0,S.si-1);renderTabs();redraw()}}
    else if(a==="find")q("findbar").hidden=!q("findbar").hidden;
    else if(a==="fnext"){const h=find(true);if(h){select(h[0],h[1],false);q("fmsg").textContent=""}else q("fmsg").textContent="Not found"}
    else if(a==="frep"||a==="frall"){const t=q("fq").value,rp=q("fr").value;if(!t)return;const re=new RegExp(esr(t),"gi");
      if(a==="frep"){if(re.test(raw(S.ar,S.ac))){const nv=raw(S.ar,S.ac).replace(new RegExp(esr(t),"i"),()=>rp);mutate(sh=>setRaw(sh,S.ar,S.ac,nv),[K(S.ar,S.ac)])}const h=find(true);if(h)select(h[0],h[1],false)}
      else{const keys=Object.keys(cur().cells).filter(k=>{const [r,c]=k.split(",").map(Number);return raw(r,c).toLowerCase().includes(t.toLowerCase())});mutate(sh=>keys.forEach(k=>{const [r,c]=k.split(",").map(Number);setRaw(sh,r,c,raw(r,c).replace(re,()=>rp))}),keys);q("fmsg").textContent=keys.length+" cell(s) changed"}}
    if(!["find","fnext","frep","frall","rensheet","addsheet","delsheet","editcell"].includes(a))main.focus({preventScroll:true})});
  q("fs").addEventListener("change",e=>style(s=>{if(+e.target.value===11)delete s.fs;else s.fs=+e.target.value}));
  q("ff").addEventListener("change",e=>style(s=>{if(!e.target.value)delete s.ff;else s.ff=e.target.value}));
  q("tc").addEventListener("input",e=>style(s=>{s.c=e.target.value}));q("bg").addEventListener("input",e=>style(s=>{s.bg=e.target.value}));
  q("nf").addEventListener("change",e=>style(s=>{if(e.target.value==="General")delete s.nf;else s.nf=e.target.value}));
  q("bds").addEventListener("change",e=>{doBorders(e.target.value);e.target.value=""});
  q("frz").addEventListener("change",e=>{if(e.target.value)setFreeze(e.target.value);e.target.value=""});
  q("name").addEventListener("change",e=>{const n=e.target.value.trim();if(n)o.onRename(n)});
  main.addEventListener("keydown",e=>{if(editing)return;const k=e.key,mod=e.ctrlKey||e.metaKey,mv=(dr,dc)=>{select((e.shiftKey?S.er:S.ar)+dr,(e.shiftKey?S.ec:S.ac)+dc,e.shiftKey);e.preventDefault()};
    if(mod){const l=k.toLowerCase();if(l==="z"){e.shiftKey?redo():undo();e.preventDefault()}else if(l==="y"){redo();e.preventDefault()}else if(l==="b"||l==="i"||l==="u"){tog(l);e.preventDefault()}
      else if(l==="d"){fillSel(nr(),"down");e.preventDefault()}else if(l==="r"){fillSel(nr(),"right");e.preventDefault()}
      else if(l==="a"){S.r1=S.c1=1;S.r2=NR;S.c2=NC;paint();e.preventDefault()}return}
    if(k==="ArrowDown")mv(1,0);else if(k==="ArrowUp")mv(-1,0);else if(k==="ArrowLeft")mv(0,-1);else if(k==="ArrowRight")mv(0,1);
    else if(k==="Tab"){select(S.ar,S.ac+(e.shiftKey?-1:1),false);e.preventDefault()}else if(k==="Enter"||k==="F2"){startEdit();e.preventDefault()}
    else if(k==="Delete"||k==="Backspace"){clearSel();e.preventDefault()}else if(k.length===1&&!e.altKey){startEdit(k);e.preventDefault()}});

  renderTabs();redraw();
  return{S,select,startEdit,commit:t=>commit(t,0,0),mutate,undo,redo,paint,pasteText,flush,setCell:(r,c,t)=>mutate(sh=>setRaw(sh,r,c,t),[K(r,c)]),raw,calc:()=>calc,fillTo,doMerge,doBorders,setFreeze,doWrap,
    destroy(){closed=true;clearTimeout(timer);document.removeEventListener("mousemove",onMove);document.removeEventListener("mouseup",onUp);document.removeEventListener("pointerup",onUp);document.removeEventListener("pointercancel",onUp)}}}

/* ---------- SmartSheet workspace (list + editor) ---------- */
export function init(ctx){
  const {host}=ctx,st=store(ctx);let items=[],ed=null,unsub=null,filter="";
  if(!document.getElementById("ss-css")){const s=document.createElement("style");s.id="ss-css";s.textContent=CSS;document.head.appendChild(s)}
  host.innerHTML=`<div data-r="list"><div class="card ss-page"><h2>SmartSheet</h2><div class="ss-bar"><button class="btn" data-a="new">New spreadsheet</button><button class="btn2" data-a="upload">Upload Excel / CSV</button><input type="file" data-r="file" accept=".xlsx,.xls,.csv" hidden><input type="search" data-r="search" placeholder="Search spreadsheets"><span data-r="msg" class="m"></span></div>
  <div data-r="recent"></div><div data-r="table"></div></div></div><div data-r="editor" hidden></div><div class="pop" data-r="pop" hidden></div>`;
  const q=n=>host.querySelector(`[data-r="${n}"]`),msg=t=>{q("msg").textContent=t};
  const when=s=>{const d=s&&s.toDate?s.toDate():null;return d?d.toLocaleString([], {day:"2-digit",month:"short",year:"numeric",hour:"2-digit",minute:"2-digit"}):"-"};
  const ms=s=>s&&s.toMillis?s.toMillis():0;
  function renderList(){const L=items.filter(x=>x.name.toLowerCase().includes(filter.toLowerCase())).sort((a,b)=>ms(b.updatedAt)-ms(a.updatedAt));
    q("recent").innerHTML=L.length&&!filter?`<div class="ss-cards">${L.slice(0,4).map(x=>`<div class="ss-card" data-open="${x.id}"><b>${esc(x.name)}</b><span>${when(x.updatedAt)}</span></div>`).join("")}</div>`:"";
    q("table").innerHTML=L.length?`<div class="tw"><table><tr><th>Name</th><th>Owner</th><th>Sheets</th><th>Last modified</th><th></th></tr>${L.map(x=>`<tr><td><b>${esc(x.name)}</b></td><td>${esc(x.ownerName||"")}</td><td>${x.sheets||1}</td><td>${when(x.updatedAt)}</td>
      <td class="acts"><button class="btn2 sm" data-open="${x.id}">Open</button><button class="btn2 sm" data-more="${x.id}">More &#9662;</button></td></tr>`).join("")}</table></div>`:'<div class="empty">No spreadsheets yet. Create one or upload an Excel file.</div>'}
  const byId=id=>items.find(x=>x.id===id);
  async function download(meta,kind,model,si){try{model=model||await st.load(meta);const base=meta.name.replace(/[^\w. -]+/g,"_");
    if(kind==="csv")ctx.save(new Blob(["\uFEFF"+toCsv(model,si||0)],{type:"text/csv"}),base+".csv");else ctx.save(new Blob([await toXlsx(ctx.ExcelJS,model)],{type:"application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"}),base+".xlsx")}catch(e){msg("Download failed: "+e.message)}}
  async function open(id){const meta=byId(id);if(!meta)return;msg("Opening...");
    try{const model=await st.load(meta);msg("");q("list").hidden=true;const box=q("editor");box.hidden=false;box.innerHTML='<div class="ss-edit"></div>';let parts=meta.parts||1;
      ed=createEditor(box.firstChild,{model,name:meta.name,
        onSave:async m=>{parts=await st.save(id,m,parts)},onRename:async n=>{await st.rename(id,n);meta.name=n},
        onClose:()=>{ed.destroy();ed=null;box.hidden=true;box.innerHTML="";q("list").hidden=false},onDownload:(k,m,si)=>download(meta,k,m,si)})}
    catch(e){msg("Could not open: "+e.message);q("list").hidden=false}}
  async function create(name,model){const id=crypto.randomUUID();msg("Creating...");try{await st.create(id,name,model);const t0=Date.now();while(!byId(id)&&Date.now()-t0<4000)await new Promise(r=>setTimeout(r,100));await open(id)}catch(e){msg("Could not create: "+e.message)}}
  host.addEventListener("click",async e=>{const pop=q("pop"),mb=e.target.closest("[data-more]");if(!mb||pop.dataset.for===mb.dataset.more)pop.hidden=true;
    if(mb){const m=byId(mb.dataset.more);if(pop.dataset.for===m.id&&!pop.hidden){pop.hidden=true;return}
      pop.innerHTML=(m.owner===ctx.uid?`<button data-rn="${m.id}">Rename</button>`:"")+`<button data-dl="${m.id}">Download XLSX</button><button data-csv="${m.id}">Export CSV</button><button class="danger" data-rm="${m.id}">Delete</button>`;
      pop.dataset.for=m.id;pop.hidden=false;const rc=mb.getBoundingClientRect();pop.style.top=Math.max(8,Math.min(rc.bottom+4,window.innerHeight-pop.offsetHeight-8))+"px";pop.style.left=Math.max(8,Math.min(rc.right-pop.offsetWidth,window.innerWidth-pop.offsetWidth-8))+"px";return}
    const b=e.target.closest("[data-a],[data-open],[data-rn],[data-dl],[data-csv],[data-rm]");if(!b)return;pop.hidden=true;
    if(b.dataset.a==="new"){const n=(prompt("Spreadsheet name","Untitled spreadsheet")||"").trim();if(n)create(n,blankModel())}
    else if(b.dataset.a==="upload")q("file").click();
    else if(b.dataset.open)open(b.dataset.open);
    else if(b.dataset.rn){const m=byId(b.dataset.rn),n=(prompt("New name",m.name)||"").trim();if(n)try{await st.rename(m.id,n)}catch(er){msg("Rename failed: "+er.message)}}
    else if(b.dataset.dl)download(byId(b.dataset.dl),"xlsx");else if(b.dataset.csv)download(byId(b.dataset.csv),"csv");
    else if(b.dataset.rm){const m=byId(b.dataset.rm);if(confirm('Delete "'+m.name+'" permanently?'))try{await st.remove(m)}catch(er){msg("Delete failed: "+er.message)}}});
  q("search").addEventListener("input",e=>{filter=e.target.value;renderList()});
  q("file").addEventListener("change",async e=>{const f=e.target.files[0];e.target.value="";if(!f)return;msg("Reading file...");
    try{const ext=(f.name.split(".").pop()||"").toLowerCase(),name=f.name.replace(/\.[^.]+$/,"");let model;
      if(ext==="csv")model=fromCsv(await f.text(),name.slice(0,31));else if(ext==="xls")model=fromXls(ctx.XLSX,await f.arrayBuffer());else if(ext==="xlsx")model=await fromXlsx(ctx.ExcelJS,await f.arrayBuffer());else throw new Error("Use .xlsx, .xls or .csv files");
      await create(name,model)}catch(er){msg("Upload failed: "+er.message)}});
  unsub=st.watch(l=>{items=l;renderList()},er=>msg("Could not load spreadsheets: "+er.message));
  return{flush:async()=>{if(ed)await ed.flush()},destroy(){if(ed){ed.destroy();ed=null}if(unsub)unsub();host.innerHTML=""},_open:open,_editor:()=>ed}}
