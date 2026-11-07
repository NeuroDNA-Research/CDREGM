import fs from 'node:fs/promises';
import { Workbook } from '@oai/artifact-tool';

const dir = new URL('./', import.meta.url);
const years = Array.from({length:10}, (_,i) => String(2017+i));
const decode = s => s.replaceAll('&amp;', '&').replaceAll('&#x27;', "'").replaceAll('&quot;', '"').replaceAll('&#39;', "'");
const countries = new Map();
const sourceCounts = {};
for (const year of years) {
 const html = await fs.readFile(new URL(year==='2026'?'source.html':`ranking_${year}.html`,dir),'utf8');
 if(!html.includes(`by Country ${year}`) && !html.includes(`by Country in ${year}`)) throw Error('Wrong page year '+year);
 const ranks = [...html.matchAll(/<tr[^>]*>\s*<td class="fw-bold">(\d+)<\/td>([\s\S]*?)<\/tr>/g)].map(m => {
  const link = m[2].match(/href="\/en\/macro\/(?:indicator\/gdp_per_capita_ppp|country)\/([A-Z]{3})\/"[^>]*>([^<]+)<\/a>/);
  const cells = [...m[2].matchAll(/<td class="text-end(?: text-muted)?">([^<]+)<\/td>/g)].map(x=>x[1]);
  if(!link || cells.length!==2) throw Error('Unparsed ranking row '+m[1]);
  return {code:link[1], name:decode(link[2]), latest:Number(cells[0].replaceAll(',','')), year:cells[1]};
 });
 if(ranks.length<190 || new Set(ranks.map(r=>r.code)).size!==ranks.length) throw Error('Invalid coverage '+year);
 sourceCounts[year]={rankingRows:ranks.length,exactYearRows:ranks.filter(r=>r.year===year).length};
 for(const r of ranks) {
   if(!countries.has(r.code)) countries.set(r.code,{code:r.code,name:r.name,values:{}});
   if(r.year===year) countries.get(r.code).values[year]=r.latest;
 }
}
const rows=[...countries.values()].filter(r=>Object.keys(r.values).length).sort((a,b)=>a.name.localeCompare(b.name,'en')).map(r=>[r.code,r.name,'International dollars',...years.map(y=>r.values[y]??null)]);
const output = Workbook.create();
const sheet = output.worksheets.add('GDP per capita PPP');
const matrix=[['country_code','country','unit',...years],...rows];
sheet.getRangeByIndexes(0,0,matrix.length,13).values=matrix;
output.recalculate();
const checked=sheet.getUsedRange().values;
if(JSON.stringify(checked)!==JSON.stringify(matrix)) throw Error('Write validation failed');
const encode=v=> v==null?'':/[",\r\n]/.test(String(v))?'"'+String(v).replaceAll('"','""')+'"':String(v);
await fs.writeFile(new URL('gdp_per_capita_ppp_2017_2026.csv',dir), '\uFEFF'+checked.map(r=>r.map(encode).join(',')).join('\r\n')+'\r\n','utf8');
const exported=await Workbook.fromCSV((await fs.readFile(new URL('gdp_per_capita_ppp_2017_2026.csv',dir),'utf8')).replace(/^\uFEFF/,''),{sheetName:'Verify'});
const reread=exported.worksheets.getItemAt(0).getUsedRange().values;
for(let r=0;r<matrix.length;r++) for(let c=0;c<13;c++) if(String(reread[r][c]??'')!==String(matrix[r][c]??'')) throw Error(`Round-trip mismatch ${r},${c}`);
console.log(JSON.stringify({countries:rows.length,years,sourceCounts,missingByYear:Object.fromEntries(years.map((y,i)=>[y,rows.filter(r=>r[i+3]===null).length])),spotChecks:rows.filter(r=>['USA','JPN','SGP','SSD'].includes(r[0]))}));
