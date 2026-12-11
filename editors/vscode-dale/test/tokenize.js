const fs=require('fs'),path=require('path');
const vsctm=require('vscode-textmate'),onig=require('vscode-oniguruma');
const wasm=fs.readFileSync(path.join(__dirname,'node_modules/vscode-oniguruma/release/onig.wasm')).buffer;
const lib=onig.loadWASM(wasm).then(()=>({createOnigScanner:p=>new onig.OnigScanner(p),createOnigString:s=>new onig.OnigString(s)}));
const reg=new vsctm.Registry({onigLib:lib,loadGrammar:async()=>vsctm.parseRawGrammar(fs.readFileSync(process.argv[2],'utf8'),process.argv[2])});
reg.loadGrammar('source.dale').then(g=>{
  const lines=fs.readFileSync(process.argv[3],'utf8').split('\n');let st=vsctm.INITIAL;const full=process.argv[4]==='full';
  const counts={};let bad=[];
  lines.forEach((l,i)=>{const r=g.tokenizeLine(l,st);st=r.ruleStack;
    for(const t of r.tokens){const txt=l.slice(t.startIndex,t.endIndex);const sc=t.scopes[t.scopes.length-1];
      if(full&&txt.trim())console.log(i+1,JSON.stringify(txt),t.scopes.slice(1).join(' '));
      if(sc.startsWith('invalid'))bad.push([i+1,txt]);
      counts[sc]=(counts[sc]||0)+1;}});
  console.log('end depth', st.depth, 'invalid', JSON.stringify(bad));
});
