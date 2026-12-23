/* Pagination DOM : réservations fixes + flux éditorial dans les zones libres. */
(function(){
  "use strict";
  // Fonction pure, également testable sous Node sans navigateur.
  function rectanglesLibres(reservations,ncol,lignes){
    const w=12/ncol;
    const occ=Array.from({length:lignes},()=>Array(12).fill(false));
    for(const {x,y,w,h} of reservations){
      for(let j=+y-1;j<+y-1+ +h;j++)
        for(let i=+x-1;i<+x-1+ +w;i++)occ[j][i]=true;
    }
    const result=[];
    for(let x=0;x<12;x+=w){
      let y=0;
      const libre=j=>!occ[j].slice(x,x+w).some(Boolean);
      while(y<lignes){
        if(!libre(y)){y++;continue;}
        let fin=y+1;
        while(fin<lignes&&libre(fin))fin++;
        result.push({x:x+1,y:y+1,w,h:fin-y,colonne:x/w+1});
        y=fin;
      }
    }
    return result;
  }
  // Recherche d'une hauteur commune : conserver une solution connue
  // réalisable, même si les coupures de paragraphes ne sont pas linéaires.
  function chercherHauteur(bas,haut,essai,tolerance=1){
    const plein=haut;
    if(!essai(haut))return null;
    for(let i=0;i<20&&haut-bas>tolerance;i++){
      const milieu=(bas+haut)/2;
      if(essai(milieu))haut=milieu;else bas=milieu;
    }
    // Ne jamais retenir un résultat qui n'a pas passé le test.
    return essai(haut)?haut:(essai(plein)?plein:null);
  }
  function repartirEspace(espace,n){
    return n>0?Math.max(0,espace)/n:0;
  }
  if(typeof module!=="undefined"&&module.exports&&typeof document==="undefined"){
    module.exports={rectanglesLibres,chercherHauteur,repartirEspace};return;
  }
  const doc=document.querySelector(".pub-document[data-flux='true']");
  const source=document.getElementById("pub-flux-source");
  if(!doc||!source)return;
  const ncol=Number(doc.dataset.ncol), lignes=Number(doc.dataset.lignes);
  const original=Array.from(doc.querySelectorAll(".pub-page"));
  const info=document.getElementById("pub-diagnostic");
  const nav=document.querySelector(".pub-toolbar nav");
  const maxExtra=200;
  let running=false;
  let derniereMesure=null;
  let force=false;
  let minuterie=null;
  const grilleInitiale=original[0]?.querySelector(".pub-grid");
  if(!grilleInitiale)return;

  // Une iframe srcdoc peut être chargée alors que son onglet est masqué.
  // Les dimensions de window ne suffisent pas à établir que le texte
  // est mesurable : contrôler la grille, le cadre quand il est accessible
  // et une vraie boîte de texte.
  function mesurer(){
    try{
      const cadre=window.frameElement;
      if(cadre&&(!cadre.getClientRects().length||
         cadre.clientWidth<1||cadre.clientHeight<1))return null;
    }catch(e){ /* iframe dont le document parent est inaccessible */ }
    if(!grilleInitiale.getClientRects().length||
       grilleInitiale.clientWidth<1||grilleInitiale.clientHeight<1)return null;

    // Mesurer une vraie boîte de texte, sans intervenir dans la grille.
    const sonde=document.createElement("span");
    sonde.textContent="Mesure";
    sonde.style.cssText="position:absolute;visibility:hidden;white-space:nowrap;pointer-events:none;left:0;top:0";
    grilleInitiale.append(sonde);
    const r=sonde.getBoundingClientRect();
    sonde.remove();
    if(r.width<1||r.height<1)return null;
    return [
      grilleInitiale.clientWidth,grilleInitiale.clientHeight,
      document.documentElement.clientWidth,document.documentElement.clientHeight,
      r.width,r.height
    ].join(":");
  }

  class MesureIndisponible extends Error {}


  function zones(page){
    const grid=page.querySelector(".pub-grid");
    const reservations=Array.from(grid.querySelectorAll(".pub-bloc"),b=>b.dataset);
    return rectanglesLibres(reservations,ncol,lignes).map(r=>{
      const z=document.createElement("section");
      z.className="pub-flux-zone";
      z.style.cssText=`--x:${r.x};--y:${r.y};--w:${r.w};--h:${r.h}`;
      z.dataset.colonne=String(r.colonne);
      z.dataset.ligne=String(r.y);
      z.setAttribute("aria-label",`Texte, colonne ${r.colonne}`);
      grid.insertBefore(z,grid.querySelector(".pub-grille"));
      return z;
    });
  }

  function fits(z){
    if(z.clientHeight<1||z.clientWidth<1||!z.getClientRects().length)
      throw new MesureIndisponible("Zone de texte sans dimensions.");
    return z.scrollHeight<=z.clientHeight+1&&z.scrollWidth<=z.clientWidth+1;
  }
  function essaye(z,node){
    z.appendChild(node);
    if(fits(z))return true;
    node.remove();return false;
  }
  // Fragmenter uniquement les paragraphes aux limites des mots ; Range
  // conserve le balisage inline (gras, liens, emphase, etc.).
  function points(p){
    const all=[];
    const walker=document.createTreeWalker(p,NodeFilter.SHOW_TEXT);
    let node;
    while((node=walker.nextNode())){
      const re=/\s+|[-–—]/gu;
      let m;
      while((m=re.exec(node.data)))all.push([node,m.index+m[0].length]);
      if(node.length)all.push([node,node.length]);
    }
    return all;
  }
  function frag(p,point,first){
    const r=document.createRange();
    r.selectNodeContents(p);
    if(first)r.setEnd(...point);else r.setStart(...point);
    const copy=p.cloneNode(false);
    copy.append(r.cloneContents());
    if(!first){
      copy.removeAttribute("id");
      copy.querySelectorAll("[id]").forEach(n=>n.removeAttribute("id"));
      copy.classList.add("pub-suite");
    }
    return copy;
  }
  function split(z,p){
    if(p.tagName!=="P")return null;
    const ps=points(p);
    let lo=0,hi=ps.length-1,best=-1;
    while(lo<=hi){
      const mid=Math.floor((lo+hi)/2);
      const cut=frag(p,ps[mid],true);
      if(!cut.textContent.trim()){lo=mid+1;continue;}
      z.append(cut);
      const ok=fits(z);cut.remove();
      if(ok){best=mid;lo=mid+1;}else hi=mid-1;
    }
    if(best<0)return null;
    const a=frag(p,ps[best],true),b=frag(p,ps[best],false);
    if(!essaye(z,a))return null;
    return b.textContent.trim()||b.querySelector("img,svg,br")?b:false;
  }
  const estTitre=n=>/^H[1-6]$/.test(n.tagName||"");

  function queue(){
    const out=[];
    const push=(n,herite={})=>{
      if(n.nodeType===Node.TEXT_NODE){
        if(n.textContent.trim()){
          const p=document.createElement("p");
          p.append(n.cloneNode());
          if(herite.fontSize)p.style.fontSize=herite.fontSize;
          if(herite.lineHeight)p.style.lineHeight=herite.lineHeight;
          out.push(p);
        }
      }else if(n.nodeType===Node.ELEMENT_NODE){
        if(n.matches("div,section,article")&&!n.classList.length&&!n.id){
          const style={
            fontSize:n.style.fontSize||herite.fontSize,
            lineHeight:n.style.lineHeight||herite.lineHeight
          };
          Array.from(n.childNodes).forEach(enfant=>push(enfant,style));
        }else{
          const c=n.cloneNode(true);
          // Les intertitres conservent leur propre typographie CSS.
          if(!estTitre(c)){
            if(!c.style.fontSize&&herite.fontSize)c.style.fontSize=herite.fontSize;
            if(!c.style.lineHeight&&herite.lineHeight)c.style.lineHeight=herite.lineHeight;
          }
          out.push(c);
        }
      }
    };
    Array.from((source.content||source).childNodes).forEach(n=>push(n));
    return out;
  }

  function debut(n){
    // Tester le début du paragraphe réel plutôt qu'une chaîne arbitraire.
    if(n.tagName==="P"){
      const ps=points(n);
      if(ps.length)return frag(n,ps[Math.min(ps.length-1,5)],true);
    }
    return n.cloneNode(true);
  }

  function remplir(z,q){
    let avance=false;
    while(q.length){
      const n=q[0],clone=n.cloneNode(true);
      if(essaye(z,clone)){
        // Un intertitre doit rester avec le début du bloc suivant.
        if(estTitre(n)&&q.length>1){
          const probe=debut(q[1]);
          if(!essaye(z,probe)){clone.remove();break;}
          probe.remove();
        }
        q.shift();avance=true;continue;
      }
      const reste=split(z,n);
      if(reste===null)break;
      avance=true;
      if(reste===false)q.shift();else q[0]=reste;
      break;
    }
    return avance;
  }

  // Sur la dernière page de texte, abaisser progressivement la limite
  // commune des zones. Pour les zones de hauteurs différentes (figures),
  // ne jamais dépasser leur bord inférieur fixé par le template.
  function equilibrer(liste,avant){
    if(liste.length<2||!avant.length)return;
    const grille=liste[0].parentElement.getBoundingClientRect();
    const mesures=liste.map(z=>{
      const r=z.getBoundingClientRect();
      return {z,haut:r.top-grille.top,bas:r.bottom-grille.top,h:r.height};
    });
    const mini=Math.min(...mesures.map(r=>r.haut));
    const maxi=Math.max(...mesures.map(r=>r.bas));

    function essai(limite){
      const q=avant.slice();
      for(const r of mesures){
        const z=r.z;
        z.replaceChildren();
        z.style.removeProperty("height");
        z.style.removeProperty("align-self");
        const h=Math.min(r.h,Math.max(0,limite-r.haut));
        if(h<r.h-0.2){
          z.style.alignSelf="start";
          z.style.height=h+"px";
        }
        // Une zone entièrement en dessous de la limite reste vide.
        const s=getComputedStyle(z);
        const reserve=(parseFloat(s.paddingTop)||0)+(parseFloat(s.paddingBottom)||0)
          +(parseFloat(s.borderTopWidth)||0)+(parseFloat(s.borderBottomWidth)||0);
        if(q.length&&h>reserve+2)remplir(z,q);
      }
      return q.length===0;
    }
    const limite=chercherHauteur(mini,maxi,essai);
    if(limite===null){
      // Reconstituer la pagination initiale ; jamais de perte de texte.
      for(const r of mesures){
        r.z.style.removeProperty("height");
        r.z.style.removeProperty("align-self");
      }
      if(!essai(maxi))throw new Error("Impossible de restaurer la dernière page.");
    }
  }

  // Compensation verticale : ne pas toucher aux interlignes ni aux
  // titres. Répartir uniquement l'espace résiduel entre les blocs,
  // sans créer d'espaces disproportionnés si un bloc est indivisible.
  function justifier(z){
    const blocs=Array.from(z.children);
    if(blocs.length<2)return;
    const dernier=blocs[blocs.length-1];
    const cibles=blocs.slice(0,-1).filter(n=>!estTitre(n));
    if(!cibles.length)return;
    const style=getComputedStyle(z);
    const bas=z.getBoundingClientRect().bottom-(parseFloat(style.paddingBottom)||0)
      -(parseFloat(style.borderBottomWidth)||0);
    // Garder un pixel de sécurité pour les arrondis du navigateur.
    const libre=bas-dernier.getBoundingClientRect().bottom-1;
    if(libre<0.7)return;
    const max=parseFloat(style.getPropertyValue("--pub-compensation-max"))||18;
    const supplement=Math.min(max,repartirEspace(libre,cibles.length));
    const anciens=[...cibles,dernier].map(n=>({n,m:n.style.marginBottom}));
    const marges=cibles.map(n=>parseFloat(getComputedStyle(n).marginBottom)||0);
    dernier.style.marginBottom="0px";
    cibles.forEach((n,i)=>n.style.marginBottom=(marges[i]+supplement)+"px");
    if(!fits(z)){
      anciens.forEach(({n,m})=>n.style.marginBottom=m);
      return;
    }
    // En raison des marges fusionnées, mesurer et corriger une fois
    // les éventuels pixels restants, sans repousser le texte hors cadre.
    let residu=bas-dernier.getBoundingClientRect().bottom-1;
    if(residu>0.8&&supplement<max){
      const addition=Math.min(max-supplement,repartirEspace(residu,cibles.length));
      const sauvegarde=cibles.map(n=>n.style.marginBottom);
      cibles.forEach((n,i)=>n.style.marginBottom=(marges[i]+supplement+addition)+"px");
      if(!fits(z))cibles.forEach((n,i)=>n.style.marginBottom=sauvegarde[i]);
    }
    z.dataset.pubJustifie="true";
  }

  function remplirPage(p,q){
    const liste=zones(p),avant=q.slice();
    let avance=false;
    for(const z of liste)if(q.length)avance=remplir(z,q)||avance;
    // Un dernier feuillet qui n'est pas plein doit répartir ses blocs
    // sur les colonnes au lieu de remplir la première uniquement.
    if(avant.length&&!q.length&&avance)equilibrer(liste,avant);
    for(const z of liste)if(z.children.length)justifier(z);
    return avance;
  }

  function nouvellePage(){
    const p=original[original.length-1].cloneNode(true);
    p.classList.add("pub-flux-ajoutee");
    p.querySelectorAll(".pub-bloc,.pub-flux-zone").forEach(n=>n.remove());
    if(original.length===1){const brand=p.querySelector(".pub-brand");if(brand)brand.textContent=document.title;}
    doc.append(p);return p;
  }
  function numeroter(){
    const pages=Array.from(doc.querySelectorAll(".pub-page"));
    pages.forEach((p,i)=>{
      p.id="page-"+(i+1);
      const f=p.querySelector(".pub-footer span:last-child");
      if(f)f.textContent=(i+1)+" / "+pages.length;
    });
    if(nav){
      nav.replaceChildren();
      pages.forEach((p,i)=>{
        const a=document.createElement("a");
        a.href="#"+p.id;a.textContent=String(i+1);nav.append(a);
      });
    }
    return pages.length;
  }
  function nettoyer(){
    doc.querySelectorAll(".pub-flux-ajoutee,.pub-flux-zone,.pub-flux-erreur").forEach(n=>n.remove());
  }

  // En cas d'erreur, rendre le texte consultable, même sans mise en page.
  function secours(q,message){
    const e=document.createElement("section");
    e.className="pub-flux-erreur";
    e.style.cssText="display:block;overflow:visible;max-width:100%;height:auto";
    const title=document.createElement("strong");
    title.textContent=message;
    e.append(title,...q);
    doc.append(e);
  }

  function paginer(recalcul=false){
    if(running)return;
    const mesure=mesurer();
    if(mesure===null){
      // Ne pas effacer un rendu existant tant que l'onglet est masqué.
      derniereMesure=null;
      doc.dataset.fluxEtat="attente";
      return;
    }
    if(!recalcul&&mesure===derniereMesure)return;
    running=true;
    try{
      const q=queue();
      nettoyer();
      for(const p of original)remplirPage(p,q);
      let extra=0;
      while(q.length&&extra<maxExtra){
        const p=nouvellePage();
        if(!remplirPage(p,q)){p.remove();break;}
        extra++;
      }
      if(q.length){
        secours(q,"Contenu non paginé : bloc trop grand ou limite de sécurité atteinte. Utiliser une case réservée pour ce bloc.");
      }
      const count=numeroter();
      const debordements=Array.from(doc.querySelectorAll(".pub-bloc")).filter(b=>b.scrollHeight>b.clientHeight+1||b.scrollWidth>b.clientWidth+1).length;
      if(info)info.textContent=count+" page(s) · "+(q.length?"texte restant non paginé":debordements?debordements+" réservation(s) à ajuster":"flux réparti");
      doc.dataset.fluxEtat=q.length?"incomplet":"ok";
      derniereMesure=mesure;
    }catch(e){
      nettoyer();
      if(e instanceof MesureIndisponible){
        // Réessayer si le navigateur n'a pas encore mis en page l'iframe.
        derniereMesure=null;
        doc.dataset.fluxEtat="attente";
        if(info)info.textContent="En attente de dimensions utilisables";
        // Garder le texte accessible même si la mise en page échoue.
        secours(queue(),"Texte en attente de pagination.");
      }else{
        derniereMesure=mesure;
        doc.dataset.fluxEtat="erreur";
        console.error("[flexidashR] Pagination :",e);
        if(info)info.textContent="Erreur de pagination";
        secours(queue(),"Erreur de pagination : "+e.message);
      }
      numeroter();
    }finally{
      running=false;
    }
  }

  // Regrouper les événements rapprochés. Le délai ne dépend pas de
  // requestAnimationFrame, qui peut être suspendu dans une iframe masquée.
  function planifier(recalcul=false){
    force=force||recalcul;
    if(minuterie!==null)return;
    minuterie=window.setTimeout(()=>{
      minuterie=null;
      const f=force;
      force=false;
      paginer(f);
    },50);
  }

  planifier(true);
  if(document.fonts)document.fonts.ready.then(()=>planifier(true));
  window.addEventListener("load",()=>planifier(true));
  window.addEventListener("resize",()=>planifier(true));
  document.addEventListener("visibilitychange",()=>planifier(true));
  window.addEventListener("beforeprint",()=>paginer(true));
  window.addEventListener("afterprint",()=>planifier(true));

  if(typeof ResizeObserver!=="undefined"){
    const observateur=new ResizeObserver(()=>planifier());
    observateur.observe(grilleInitiale);
    try{
      if(window.frameElement)observateur.observe(window.frameElement);
    }catch(e){ /* accès au parent non disponible */ }
  }

  // Les onglets de dashboard changent généralement display:none en flex.
  // Selon Firefox et le contexte file://, aucun resize n'est nécessairement
  // émis dans l'iframe. Détecter ce changement sans dépendre de tabs.js.
  // Le contrôle est léger : aucune repagination si les dimensions sont
  // inchangées, et aucun effacement lorsque le document est masqué.
  window.setInterval(()=>planifier(), 500);
})();
