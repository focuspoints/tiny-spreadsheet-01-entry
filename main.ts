import {mkdirSync,readdirSync,readFileSync,writeFileSync } from 'node:fs'
const VALUE='#VALUE!',NUM='#NUM!',DIV='#DIV/0!',NA='#N/A',NAME='#NAME?'
const ops='= <> < > <= >= & + - * / ^ %'.split(' ')
const prec=t=>+'1111112334456'[ops.indexOf(t)]
const ref=/^\$?([A-Z])\$?([1-9]\d{0,2})$/
const id=m=>+m[2]*26+m[1].charCodeAt(0)-65
const col=i=>i%26
const row=i=>i-col(i)
const word=x=>x?'TRUE':'FALSE'
const type=x=>['number','string','boolean'].indexOf(typeof x)
function num(x){
 if(typeof x!=='string')return Number(x)
 const s=x.trim()
 if(!/^[+-]?(?:\d+\.?\d*|\.\d+)(?:e[+-]?\d+)?%?$/i.test(s))throw VALUE
 return s.endsWith('%')?+s.slice(0,-1)/100:+s
}
function bool(x){
 if(typeof x!=='string')return !!x
 x=x.toUpperCase()
 if(x==='TRUE'||x==='FALSE')return x==='TRUE'
 throw VALUE
}
function text(x){
 if(typeof x==='number')return String(+x.toPrecision(15))
 return typeof x==='boolean'?word(x):x??''
}
function cmp(a,b){
 a ??= [0,'',false][type(b)]??null
 b ??= [0,'',false][type(a)]??null
 if(typeof a!==typeof b)return type(a)-type(b)
 if(typeof a==='string'){a=a.toLowerCase();b=b.toLowerCase()}
 return a<b?-1:+(a>b)
}
function check(x,date){
 if(!Number.isFinite(x)||date&&(x<61||x>2958465))throw NUM
 return x
}
function parse(s,refs){
 const ts=s.match(/"(?:[^"]|"")*"|\d+(?:\.\d+)?|\$?[A-Za-z]\w*\$?\d*|[<>]=|<>|\S/g)
 let i=0
 const eat=t=>ts[i]===t&&++i
 function atom(){
  const t=ts[i++]
  if(t==='+'||t==='-')return [t+'u',atom()]
  if(t==='('){const x=expr(1);++i;return x}
  if(t[0]==='"')return t.slice(1,-1).replaceAll('""','"')
  if(/^\d/.test(t))return +t
  const fn=t.toUpperCase()
  if(eat('(')){
   const args=[]
   if(!eat(')')){do {args.push(expr(1))} while(eat(','));++i}
   return ['f',fn,args]
  }
  const m=ref.exec(t)
  if(m){
   const a=id(m),range=!!eat(':'),b=range?id(ref.exec(ts[i++])):a
   const r=['r',Math.min(row(a),row(b))+Math.min(col(a),col(b)),Math.max(row(a),row(b))+Math.max(col(a),col(b)),range]
   refs.push(r)
   return r
  }
  if(fn==='TRUE'||fn==='FALSE')return fn==='TRUE'
  return ['?']
 }
 function expr(min){
  let a=atom()
  while(prec(ts[i])>=min){
   const op=ts[i++]
   a=op==='%'?[op,a]:[op,a,expr(prec(op)+1)]
  }
  return a
 }
 return expr(1)
}
const isRef=x=>Array.isArray(x)&&x[0]==='r'
function* cells([,a,b]){
 for(let r=row(a);r<=row(b);r+=26) for(let c=col(a);c<=col(b);c++) yield r+c
}
const folds='SUM AVERAGE MIN MAX COUNT CONCAT'.split(' ')
const arity={IF:'23',INDEX:'23',MATCH:'23',VLOOKUP:'34',LEFT:'12',RIGHT:'12',LEN:'1',DATE:'3',YEAR:'1',MONTH:'1',DAY:'1'}
const day=86400000,epoch=25569
function workbook(src){
 const data=new Map(),forms=new Map()
 for(const line of src.split('\n')){
  if(!line)continue
  const [r,s]=line.split('\t'),k=id(ref.exec(r))
  if(s[0]==='='){
   const refs=[]
   forms.set(k,{r,ast:parse(s.slice(1),refs),refs})
  } else data.set(k,s[0]==="'"?s.slice(1):s==='TRUE'?true:s==='FALSE'?false:/^-?\d+(?:\.\d+)?$/.test(s)?+s:s)
 }
 for(const f of forms.values()){
  f.edges=f.refs.flatMap(r=>[...cells(r)].filter(k=>forms.has(k)))
 }
 for(const [k,f] of forms){
  const seen=new Set()
  if(f.edges.some(function loops(j){
   if(j===k)return true
   if(seen.has(j))return false
   seen.add(j)
   return forms.get(j).edges.some(loops)
  })) data.set(k,Symbol('#CIRC!'))
 }
 function get(k,raw){
  if(!data.has(k)) try {data.set(k,calc(forms.get(k)?.ast??null))}
  catch(e){if(typeof e!=='string')throw e;data.set(k,Symbol(e))}
  const x=data.get(k)
  if(!raw&&typeof x==='symbol')throw x.description
  return x
 }
 function fold(fn,args){
  let n=0,sum=0,min=Infinity,max=-Infinity,str=''
  for(const x of args){
   const ref=isRef(x)
   for(const k of ref?cells(x):[x]) try {
    let v=ref?get(k):calc(k)
    if(fn==='CONCAT') str+=text(v)
    else if(typeof v==='number'||!ref&&(fn!=='COUNT'||v!==null)){
     v=num(v)
     n++
     sum+=v
     min=Math.min(min,v)
     max=Math.max(max,v)
    }
   } catch(e){if(fn!=='COUNT'||typeof e!=='string')throw e}
  }
  if(fn==='AVERAGE'){
   if(!n)throw DIV
   return check(sum)/n
  }
  if(fn==='SUM')return check(sum)
  return {MIN:n?min:0,MAX:n?max:0,COUNT:n,CONCAT:str}[fn]
 }
 function call(fn,args){
  if(folds.includes(fn))return fold(fn,args)
  if(!arity[fn])throw NAME
  const n=args.length
  if(n>9||!arity[fn].includes(n))throw VALUE
  const v=i=>calc(args[i]),int=i=>Math.trunc(num(v(i)))
  if(fn==='IF')return bool(v(0))?v(1):n===3?v(2):false
  if('LEN LEFT RIGHT'.includes(fn)){
   const s=text(v(0))
   if(fn==='LEN')return s.length
   const k=n===2?int(1):1
   if(k<0)throw VALUE
   return fn==='LEFT'?s.slice(0,k):s.slice(Math.max(0,s.length-k))
  }
  if(fn==='DATE'){
   const y=int(0),m=int(1),d=int(2)
   if(y<1900||y>9999)throw NUM
   return check(Date.UTC(y,m-1,d)/day+epoch,true)
  }
  const method={YEAR:'FullYear',MONTH:'Month',DAY:'Date'}[fn]
  if(method){
   const d=new Date((check(Math.floor(num(v(0))),true)-epoch)*day)
   return d['getUTC'+method]()+ +(fn==='MONTH')
  }
  const index=fn==='INDEX',down=fn==='VLOOKUP'
  const key=index?null:v(0)
  if(!index&&key===null)throw NA
  const box=args[index?0:1]
  if(!isRef(box))throw VALUE
  const [,a,b]=box,w=col(b)-col(a)+1,h=(row(b)-row(a))/26+1
  let r=1,c=1,mode=1
  if(index){
   r=int(1)
   if(n===3) c=int(2)
   else if(h===1&&w>1) [r,c]=[1,r]
  } else if(down){
   c=int(2)
   mode=+(n===3||bool(v(3)))
  } else {
   if(n===3) mode=Math.sign(int(2))
   if(w>1&&h>1)throw NA
  }
  if(r<1||c<1)throw VALUE
  if(r>h||c>w)throw '#REF!'
  if(index)return get(a+(r-1)*26+c-1)
  let pos=0,best=0
  for(const k of cells(down?['r',a,b-w+1]:box)){
   pos++
   const x=get(k,true)
   if(typeof x!==typeof key||x===null)continue
   const d=cmp(x,key)
   if(mode?d*mode>0:d!==0){if(mode)break;continue}
   best=pos
   if(!mode)break
  }
  if(!best)throw NA
  return down?get(a+(best-1)*26+c-1):best
 }
 function calc(x){
  if(!Array.isArray(x))return x
  const [op,a,b,range]=x
  if(op==='?')throw NAME
  if(op==='f')return call(a,b)
  if(op==='r'){if(range)throw VALUE;return get(a)}
  const left=calc(a)
  if(op==='+u')return left
  if(op==='&')return text(left)+text(calc(b))
  if(prec(op)===1){
   const d=cmp(left,calc(b))
   return [!d,!!d,d<0,d>0,d<=0,d>=0][ops.indexOf(op)]
  }
  const p=num(left)
  if(op==='-u')return -p
  if(op==='%')return p/100
  const q=num(calc(b))
  if(op==='^'&&p===0&&q===0)throw NUM
  if(op==='/'&&q===0||op==='^'&&p===0&&q<0)throw DIV
  return check(op==='+'?p+q:op==='-'?p-q:op==='*'?p*q:op==='/'?p/q:Math.pow(p,q))
 }
 let out=''
 for(const [k,{r}] of forms){
  const x=get(k,true)
  const s=typeof x==='string'?JSON.stringify(x):typeof x==='boolean'?word(x):typeof x==='symbol'?x.description:x??0
  out+=r+'\t'+s+'\n'
 }
 return out
}
const {MAKEFUN_INPUT_DIR:I='/input',MAKEFUN_OUTPUT_DIR:O='/output'}=process.env
for(const k of readdirSync(I).sort()){
 const dir=O+'/'+k
 mkdirSync(dir,{recursive:true})
 writeFileSync(dir+'/values.txt',workbook(readFileSync(I+'/'+k+'/workbook.txt','utf8')))
}
