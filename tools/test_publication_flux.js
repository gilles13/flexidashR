const assert=require("node:assert/strict");
const fs=require("node:fs");
const path=require("node:path");
const root=path.join(__dirname,"..");
const {rectanglesLibres}=require(path.join(root,"inst/assets/publication_flux.js"));
const csv=fs.readFileSync(path.join(root,"inst/templates/publications/flux.csv"),"utf8").trim().split(/\r?\n/).slice(1).map(l=>{
  const [page,nom,x,y,w,h]=l.split(";");
  return {page:+page,nom,x:+x,y:+y,w:+w,h:+h};
});
function cellules(r){
  let a=[];
  for(let y=r.y;y<r.y+r.h;y++)for(let x=r.x;x<r.x+r.w;x++)a.push(x+","+y);
  return a;
}
function verifier(res,ncol,lignes){
  const zones=rectanglesLibres(res,ncol,lignes);
  const cells=new Set();
  for(const r of [...res,...zones])for(const c of cellules(r)){
    assert(!cells.has(c),"Chevauchement : "+c);cells.add(c);
  }
  assert.equal(cells.size,12*lignes,"Zone libre non couverte");
  for(let i=1;i<zones.length;i++)
    assert(zones[i].x>zones[i-1].x||zones[i].x===zones[i-1].x&&zones[i].y>zones[i-1].y);
  return zones;
}
for(const n of [1,2,3]){
  const unite=12/n;
  for(let page=1;page<=4;page++){
    const res=csv.filter(r=>r.page===page).map(r=>{
      const x=Math.floor((r.x-1)/unite)*unite+1;
      return {...r,x,w:Math.ceil((r.x-1+r.w)/unite)*unite-x+1};
    });
    verifier(res,n,16);
    verifier(res.filter(r=>r.nom==="titre"),n,16);
  }
  assert.equal(verifier([],n,16).length,n);
  assert.equal(verifier([{x:1,y:1,w:12,h:16}],n,16).length,0);
}
assert.deepEqual(rectanglesLibres([{x:5,y:5,w:8,h:7}],3,16),[
  {x:1,y:1,w:4,h:16,colonne:1},
  {x:5,y:1,w:4,h:4,colonne:2},{x:5,y:12,w:4,h:5,colonne:2},
  {x:9,y:1,w:4,h:4,colonne:3},{x:9,y:12,w:4,h:5,colonne:3}
]);
console.log("OK : couverture totale, ordre de lecture, 1/2/3 colonnes, cases libres et réservées.");
