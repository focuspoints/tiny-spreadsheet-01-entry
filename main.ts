import {readFileSync,mkdirSync,writeFileSync} from 'node:fs'

type Value=number|string|boolean|null
type Box=[number,number,number?,number?]
type Expr=Value|Box|[string,...Expr[]]
const V='#VALUE!',R='#REF!',N='#NUM!',D='#DIV/0!',A='#N/A',C='#CIRC!'
const decimal=/^-?\d+(\.\d+)?$/
const literal=(s:string)=>s==='TRUE'?true:s==='FALSE'?false:decimal.test(s)?+s:s[0]==="'"?s.slice(1):s
const isBox=(e:Expr):e is Box=>Array.isArray(e)&&typeof e[0]==='number'
const str=(v:unknown)=>typeof v==='string'
const fail=(e:unknown=V)=>{throw e}

function num(v:Value){
 if(!str(v))return +(v??0)
 const m=/^([+-]?\d*\.?\d+(?:e[+-]?\d+)?)(%?)$/i.exec(v.trim())??fail()
 return +m[1]/(m[2]?100:1)
}
const text=(v:Value)=>str(v)?v:typeof v==='number'?String(+v.toPrecision(15)):String(v??'').toUpperCase()
const bool=(v:Value)=>!str(v)?!!v:/^true$/i.test(v)?true:/^false$/i.test(v)?false:fail()
function cmp(a:Value,b:Value):number{
 if(a===null)return b===null?0:-cmp(b,null)
 b??=str(a)?'':typeof a==='boolean'?false:0
 if(typeof a!==typeof b)return typeof a==='boolean'||typeof b==='number'?1:-1
 if(str(a)&&str(b))[a,b]=[a.toLowerCase(),b.toLowerCase()]
 return +(a>b)-+(a<b)
}

const prec:Record<string,number>={'=':1,'<>':1,'<':1,'>':1,'<=':1,'>=':1,'&':2,'+':3,'-':3,'*':4,'/':4,'^':5,'%':6}
function parse(s:string){
 const t=s.match(/\d+(\.\d+)?|"([^"]|"")*"|\$?[a-z_][\w.$]*|<>|[<>]=|\S/gi)!.map(x=>x[0]==='"'?x:x.replaceAll('$','').toUpperCase())
 let i=0
 function expr(min=1):Expr{
  const tok=t[i++]
  let left:Expr
  if(/^[+-]$/.test(tok))left=[tok,expr(7)]
  else if(tok==='('){left=expr();i++}
  else if(tok[0]==='"')left=tok.slice(1,-1).replaceAll('""','"')
  else if(t[i]==='('){
   const call:[string,...Expr[]]=[tok]
   if(t[++i]!==')')do{call.push(expr())}while(t[i++]===',')
   else i++
   left=call
  }else if(/^[A-Z][1-9]\d{0,2}$/.test(tok)){
   let r=+tok.slice(1),c=tok.charCodeAt(0)
   left=[r,c]
   if(t[i]===':'){
    const end=t[++i]
    i++
    let y=+end.slice(1),x=end.charCodeAt(0)
    if(r>y)[r,y]=[y,r]
    if(c>x)[c,x]=[x,c]
    left=[r,c,y,x]
   }
  }else{
   const v=literal(tok)
   left=str(v)?['?']:v
  }
  while(prec[t[i]]>=min){
   const op=t[i++]
   left=op==='%'?[op,left]:[op,left,expr(prec[op]+1)]
  }
  return left
 }
 return expr()
}

type Get=(k:string)=>Value
const key=(r:number,c:number)=>String.fromCharCode(c)+r
function* cells([r,c,y=r,x=c]:Box){
 for(;r<=y;r++)for(let j=c;j<=x;j++)yield key(r,j)
}
const fault=(e:unknown)=>str(e)?e:fail(e)
const finite=(n:number)=>Number.isFinite(n)?n:fail(N)
function evalExpr(e:Expr,get:Get):Value{
 if(!Array.isArray(e))return e
 if(isBox(e))return e.length===2?get(key(e[0],e[1])):fail()
 const [op,left,right]=e
 if(!prec[op])return builtin(op,e.slice(1),get)
 const a=evalExpr(left,get)
 if(e.length===2)return op==='+'?a:finite(num(a)/(op==='-'?-1:100))
 if(op==='&')return text(a)+text(evalExpr(right,get))
 if(prec[op]===1){
  const d=cmp(a,evalExpr(right,get))
  return op==='='?!d:op==='<>'?!!d:!d?op.length===2:op[0]==='<'?d<0:d>0
 }
 const x=num(a),y=num(evalExpr(right,get))
 if(op==='/'&&!y)throw D
 if(op==='^'&&!x&&y<=0)throw y?D:N
 return finite(op==='+'?x+y:op==='-'?x-y:op==='*'?x*y:op==='/'?x/y:Math.pow(x,y))
}

function workbook(input:string){
 const forms=new Map<string,Expr>(),memo=new Map<string,Value|[string]>()
 for(const line of input.split('\n')){
  if(!line)continue
  const [k,s]=line.split('\t')
  if(s[0]==='=')forms.set(k,parse(s.slice(1)))
  else memo.set(k,literal(s))
 }
 const deps=(e:Expr):string[]=>isBox(e)?[...cells(e)].filter(k=>forms.has(k)):Array.isArray(e)?e.slice(1).flatMap(deps):[]
 const edges=new Map(Array.from(forms,([k,e])=>[k,deps(e)]))
 for(const [ref,next] of edges){
  const seen=new Set(next)
  for(const k of seen){
   if(k===ref){memo.set(ref,[C]);break}
   for(const d of edges.get(k)!)seen.add(d)
  }
 }
 function get(k:string):Value{
  let v=memo.get(k)
  const e=forms.get(k)
  if(v===undefined&&e!==undefined){
   try{v=evalExpr(e,get)}catch(err){v=[fault(err)]}
   memo.set(k,v)
  }
  return Array.isArray(v)?fail(v[0]):v??null
 }
 let out=''
 for(const [k] of forms){
  out+=k+'\t'
  try{
   const v=get(k)
   out+=str(v)?JSON.stringify(v):typeof v==='number'?finite(v):text(v??0)
  }catch(e){out+=fault(e)}
  out+='\n'
 }
 return out
}

const groups='SUM AVERAGE MIN MAX COUNT CONCAT|LEN YEAR MONTH DAY|LEFT RIGHT|IF INDEX MATCH|DATE|VLOOKUP'.split('|').map(s=>s.split(' '))
function lookup(v:Value,b:Box,m:number,get:Get){
 let i=0,at=0
 for(const k of cells(b)){
  i++
  let x
  try{x=get(k)}catch(e){fault(e);continue}
  if(typeof x!==typeof v)continue
  const d=cmp(x,v)
  if(d*m>0)break
  if(m)at=i
  else if(!d)return i
 }
 return at||fail(A)
}
const serial=(s:number)=>s>=61&&s<=2958465?s:fail(N)
function builtin(op:string,args:Expr[],get:Get):Value{
 const n=args.length,g=groups.findIndex(a=>a.includes(op))
 if(g<0)throw '#NAME?'
 if(n<+'111233'[g]||g&&n>+'012334'[g])throw V
 const val=(i:number)=>evalExpr(args[i],get)
 const int=(i:number)=>i<n?Math.trunc(num(val(i))):1
 const box=(e:Expr)=>isBox(e)?e:fail()
 if(op==='IF')return bool(val(0))?val(1):n===3?val(2):false
 if(op==='INDEX'){
  const [r,c,y=r,x=c]=box(args[0])
  let row=int(1),col=int(2)
  if(n===2&&r===y&&c<x)[row,col]=[1,row]
  if(row<1||col<1)throw V
  if((row+=r-1)>y||(col+=c-1)>x)throw R
  return get(key(row,col))
 }
 const match=op==='MATCH'
 if(match||g===5){
  const v=val(0)??fail(A),[r,c,y=r,x=c]=box(args[1])
  const col=match?1:int(2),m=match?Math.sign(int(2)):n===4?+bool(val(3)):1
  if(match&&r<y&&c<x)throw A
  if(col<1)throw V
  if(col>x-c+1)throw R
  const at=lookup(v,[r,c,y,match?x:c],m,get)
  return match?at:get(key(r+at-1,c+col-1))
 }
 if(g===2||op==='LEN'){
  const s=text(val(0))
  if(op==='LEN')return s.length
  const k=int(1)
  if(k<0)throw V
  return op==='LEFT'?s.slice(0,k):s.slice(k?-k:s.length)
 }
 if(g===4){
  const y=int(0),m=int(1),d=int(2)
  if(y<1900||y>9999)throw N
  return serial(Date.UTC(y,m-1,d)/864e5+25569)
 }
 if(g===1){
  const d=new Date((serial(Math.floor(num(val(0))))-25569)*864e5)
  return op==='YEAR'?d.getUTCFullYear():op==='MONTH'?d.getUTCMonth()+1:d.getUTCDate()
 }
 let count=0,out='',total=0
 const fold=op==='MIN'?Math.min:op==='MAX'?Math.max:null
 for(const e of args)for(const k of isBox(e)?cells(e):[null]){
  try{
   const v=k?get(k):evalExpr(e,get)
   if(op==='CONCAT')out+=text(v)
   else if(k?typeof v==='number':v!==null||op!=='COUNT'){
    const x=num(v)
    total=fold?fold(count?total:x,x):total+x
    count++
   }
  }catch(e){if(op!=='COUNT')throw e;fault(e)}
 }
 if(op==='CONCAT')return out
 if(op==='COUNT')return count
 return count?finite(total)/(op==='AVERAGE'?count:1):op==='AVERAGE'?fail(D):0
}

const {MAKEFUN_INPUT_DIR:input='/input',MAKEFUN_OUTPUT_DIR:output='/output'}=process.env
for(let i=1;i<=10;i++){
 const path='/i'+('00'+i).slice(-3),dir=output+path
 mkdirSync(dir,{recursive:true})
 writeFileSync(dir+'/values.txt',workbook(readFileSync(input+path+'/workbook.txt','utf8')))
}
