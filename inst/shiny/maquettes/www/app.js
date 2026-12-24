/* Editeur DOM, sans dépendance JavaScript supplémentaire. */
(function () {
  "use strict";
  const clamp = (v, a, b) => Math.max(a, Math.min(b, v));
  const rect = (start, end, unite, lignes) => {
    const a = clamp(Math.floor(start.x / unite), 0, 12 / unite - 1);
    const b = clamp(Math.floor(end.x / unite), 0, 12 / unite - 1);
    const y1 = clamp(Math.floor(start.y), 0, lignes - 1);
    const y2 = clamp(Math.floor(end.y), 0, lignes - 1);
    return {x: 1 + unite * Math.min(a, b), y: 1 + Math.min(y1, y2),
            w: unite * (Math.abs(b - a) + 1), h: Math.abs(y2 - y1) + 1};
  };
  const intersect = (a,b) => a.x < b.x+b.w && b.x < a.x+a.w &&
                             a.y < b.y+b.h && b.y < a.y+a.h;
  function move(r, dx, dy, unite, lignes) {
    return {x:clamp(r.x+Math.round(dx/unite)*unite, 1, 13-r.w),
            y:clamp(r.y+Math.round(dy), 1, lignes+1-r.h), w:r.w, h:r.h};
  }
  function resize(r, pos, unite, lignes) {
    return {x:r.x, y:r.y,
            w:clamp((Math.floor(pos.x/unite)+1)*unite-r.x+1, unite, 13-r.x),
            h:clamp(Math.floor(pos.y)+2-r.y, 1, lignes+1-r.y)};
  }
  if(typeof module !== "undefined" && module.exports) {
    module.exports = {rect, intersect, move, resize}; return;
  }
  let state, drag = null;
  const $ = id => document.getElementById(id);
  const el = (tag, cls, text) => {
    const n = document.createElement(tag); if (cls) n.className=cls;
    if (text !== undefined) n.textContent=text; return n;
  };
  const labels = {figure:"Figure", tableau:"Tableau", encadre_bleu:"Encadré",
    encadre:"Bloc libre", sources:"Sources", methode:"Méthode",
    definitions:"Définitions", en_savoir_plus:"Pour en savoir plus",
    titre:"Titre", intertitre:"Intertitre", chapo:"Chapo"};
  const core = {logo1:"Logo", titre:"Titre", bandeau:"Collection · n° · date",
    logo2:"Illustration", chapo:"Chapo", pied_adresse:"Adresse",
    pied_direction:"Direction", pied_contact:"Contact", pied_issn:"ISSN",
    pied_qr:"QR code", pied_logo:"Logo"};
  function send(name, data) {
    if (state && window.Shiny) Shiny.setInputValue(name,
      Object.assign({collection:state.collection,page:state.page},data),{priority:"event"});
  }
  function place(node, r) {
    node.style.left=(r.x-1)/12*100+"%";
    node.style.top=(r.y-1)/state.lignes*100+"%";
    node.style.width=r.w/12*100+"%";
    node.style.height=r.h/state.lignes*100+"%";
  }
  function render(s) {
    if (!$( "canvas")) return;
    if(drag && (s.page !== state.page || s.collection !== state.collection)) cancel();
    state=s;
    const cases=Array.isArray(s.cases)?s.cases:[];
    s.cases=cases;
    $("canvas").style.setProperty("--lignes",s.lignes);
    $("canvas").style.setProperty("--ncol",s.ncol);
    $("page-label").textContent="Page "+s.page+" / "+s.pages;
    const tabs=[];
    for(let i=1;i<=s.pages;i++) {
      const b=el("button",i===s.page?"current":"", "Page "+i);
      b.type="button"; b.setAttribute("role","tab"); b.setAttribute("aria-selected",i===s.page);
      b.addEventListener("click",()=>send("choix_page",{page:i})); tabs.push(b);
    }
    $("page-tabs").replaceChildren(...tabs);
    const guides=[];
    for(let j=1;j<s.ncol;j++){
      const g=el("i","gouttiere"); g.style.left=j/s.ncol*100+"%"; guides.push(g);
    }
    $("guides").replaceChildren(...guides);
    const slots=[], list=[];
    for(const r of cases) {
      const slot=el("div","slot t-"+(r.locked?"socle":r.type)+(r.case===s.selected?" selected":""));
      slot.dataset.case=r.case; place(slot,r);
      slot.title=r.case+" · "+r.x+","+r.y+" · "+r.w+" × "+r.h;
      slot.append(el("strong","slot-title",r.locked?(core[r.case]||r.case):r.case));
      if(r.h>=7) slot.append(el("span","slot-meta",r.locked?"Fixe":(labels[r.type]||r.type)+" · "+r.w+" × "+r.h));
      if(!r.locked) slot.append(el("span","resize-handle"));
      slots.push(slot);
      const item=el("button","case-item"+(r.case===s.selected?" selected":""));
      item.type="button";
      item.append(el("i","swatch t-"+(r.locked?"socle":r.type)),
                  el("span","case-name",r.case),el("small","",r.locked?"Fixe":r.w+" × "+r.h));
      item.addEventListener("click",()=>send("choix_case",{case:r.case})); list.push(item);
    }
    $("cases").replaceChildren(...slots);
    $("liste-cases").replaceChildren(...list);
    if(!list.length) $("liste-cases").append(el("p","aide","Aucune réservation sur cette page."));
    const selected=cases.find(r=>r.case===s.selected);
    const disabled=!selected || selected.locked;
    for(const id of ["nom_case","type_case","edit_page","edit_ncol","edit_x","edit_y","edit_w","edit_h","appliquer","supprimer"])
      $(id).disabled=disabled;
    $("annuler").disabled=!s.undo;
  }
  function coords(e) {
    const b=$("canvas").getBoundingClientRect();
    return {x:clamp((e.clientX-b.left)/b.width*12,0,12-0.0001),
            y:clamp((e.clientY-b.top)/b.height*state.lignes,0,state.lignes-0.0001)};
  }
  function proposal(e) {
    const p=coords(e), u=state.unite, l=state.lignes;
    if(drag.action==="new") return rect(drag.start,p,u,l);
    if(drag.action==="resize") return resize(drag.r,p,u,l);
    return move(drag.r,p.x-drag.start.x,p.y-drag.start.y,u,l);
  }
  function bad(r) {
    return (state.cases||[]).some(c=>c.case!==drag.id && intersect(c,r));
  }
  function cancel(){
    drag=null;
    if($("ghost")) $("ghost").style.display="none";
  }
  function init() {
    const canvas=$("canvas");
    if(!canvas) return;
    Shiny.addCustomMessageHandler("maquette",render);
    $("zoom-range").addEventListener("input",e=>{
      $("paper").style.setProperty("--zoom",e.target.value/100);
    });
    canvas.addEventListener("pointerdown",e=>{
      if(!state||e.button!==0||drag) return;
      const slot=e.target.closest(".slot");
      const r=slot && (state.cases||[]).find(c=>c.case===slot.dataset.case);
      if(r && r.locked){send("choix_case",{case:r.case});return;}
      drag={action:r?(e.target.closest(".resize-handle")?"resize":"move"):"new",
            r:r||null,id:r?r.case:null,start:coords(e),clientX:e.clientX,clientY:e.clientY,
            pointer:e.pointerId};
      canvas.setPointerCapture(e.pointerId);
      e.preventDefault();
    });
    canvas.addEventListener("pointermove",e=>{
      if(!drag||drag.pointer!==e.pointerId) return;
      if(Math.hypot(e.clientX-drag.clientX,e.clientY-drag.clientY)<4&&!drag.moved)return;
      drag.moved=true;
      const r=proposal(e), ghost=$("ghost");
      place(ghost,r); ghost.style.display="block"; ghost.classList.toggle("bad",bad(r));
      ghost.textContent=r.w+" × "+r.h;
    });
    canvas.addEventListener("pointerup",e=>{
      if(!drag||drag.pointer!==e.pointerId)return;
      const d=drag, r=proposal(e);
      if(d.moved && !bad(r)) send("dessin",Object.assign({action:d.action,case:d.id},r));
      else if(d.id) send("choix_case",{case:d.id});
      else if(!d.moved) send("choix_case",{case:""});
      cancel();
    });
    canvas.addEventListener("pointercancel",cancel);
    canvas.addEventListener("lostpointercapture",cancel);
    document.addEventListener("keydown",e=>{if(e.key==="Escape")cancel();});
  }
  // L'événement Shiny intervient après le chargement de toutes les ressources.
  if(document.readyState==="loading") document.addEventListener("DOMContentLoaded",init);
  else init();
})();
