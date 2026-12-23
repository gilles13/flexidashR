(function(){
  const bouton=document.getElementById("pub-toggle");
  const info=document.getElementById("pub-diagnostic");
  function mesurer(){
    let n=0;
    document.querySelectorAll(".pub-bloc").forEach(b=>{
      const o=b.scrollHeight>b.clientHeight+1||b.scrollWidth>b.clientWidth+1;
      b.classList.toggle("pub-deborde",o);
      if(o)n++;
    });
    if(info&&!document.body.classList.contains("pub-mode-flux"))info.textContent=n===0?"Aucun débordement détecté":n+" bloc(s) à ajuster";
  }
  document.querySelectorAll(".pub-grille").forEach(g=>{
    const lignes=parseInt(getComputedStyle(g).getPropertyValue("--lignes"),10)||16;
    for(let i=0;i<12*lignes;i++)g.appendChild(document.createElement("i"));
  });
  if(bouton)bouton.addEventListener("click",()=>{
    const active=document.body.classList.toggle("pub-brouillon");
    bouton.setAttribute("aria-pressed",String(active));
    mesurer();
  });
  const imprimer=document.getElementById("pub-print");
  if(imprimer)imprimer.addEventListener("click",()=>window.print());
  window.addEventListener("resize",mesurer);
  window.addEventListener("load",mesurer);
  if(document.fonts)document.fonts.ready.then(mesurer);
  mesurer();
})();

document.addEventListener("click", function(e) {
    const lien = e.target.closest('a[href^="#page-"]');
    if (!lien) return;
    e.preventDefault();
    const id = lien.getAttribute("href").substring(1);
    const page = document.getElementById(id);
    if (page) {
        window.scrollTo({
            top: page.getBoundingClientRect().top
                 + window.scrollY - 70,
            behavior: "smooth"
        });
    }
});

document.querySelectorAll(".pub-en_savoir_plus a").forEach(a => {
    a.target = "_blank";
    a.rel = "noopener";
});
