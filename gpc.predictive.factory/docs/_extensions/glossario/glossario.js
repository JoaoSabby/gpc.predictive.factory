/* glossario.js: dicas dos termos marcados e controle "Voltar à leitura".
   Funciona direto do disco (file://) e sem internet. */
(function(){
  var CHAVE = "pf-glossario-origem";

  // Endereço da página sem a âncora (#...)
  function semAncora(url){ return String(url).split("#")[0]; }

  // Leitura e gravação da página de origem na sessão da aba (protegidas contra bloqueio)
  function lerOrigem(){ try { return sessionStorage.getItem(CHAVE); } catch(e){ return null; } }
  function gravarOrigem(valor){
    try {
      if(valor === null){ sessionStorage.removeItem(CHAVE); } else { sessionStorage.setItem(CHAVE, valor); }
    } catch(e){}
  }

  var paginaAtual = semAncora(location.href);

  // 1. Dicas: mesma biblioteca das notas e citacoes do Quarto, com tema proprio
  //    (pf-glossario, em estilo/pf.css). Aparecem com o mouse e com o foco do teclado; Esc fecha.
  var termos = document.querySelectorAll("a.termo-glossario[data-gl-def]");
  if(window.tippy && termos.length){
    var dicas = window.tippy(termos, {
      content: function(el){ return el.getAttribute("data-gl-def"); },
      theme: "pf-glossario",
      placement: "bottom-start",
      maxWidth: 420,
      delay: [100, 0],
      arrow: false
    });
    document.addEventListener("keydown", function(ev){
      if(ev.key === "Escape"){ dicas.forEach(function(d){ d.hide(); }); }
    });
  } else {
    // Sem a biblioteca de dicas: usa a dica nativa do navegador
    termos.forEach(function(el){ el.title = el.getAttribute("data-gl-def"); });
  }

  // 2. Ao clicar em um termo, guarda a página de origem e a posição de leitura.
  //    O Quarto desliga a restauração automática de rolagem (history.scrollRestoration),
  //    por isso a posição é guardada e restaurada aqui.
  document.addEventListener("click", function(ev){
    var link = ev.target.closest ? ev.target.closest("a.termo-glossario") : null;
    if(link && semAncora(link.href) !== paginaAtual){
      gravarOrigem(paginaAtual);
      try { sessionStorage.setItem(CHAVE + "-rolagem", String(window.scrollY)); } catch(e){}
    }
  });

  // 3. De volta à origem: restaura a posição de leitura e limpa a marca
  function restaurarPosicao(){
    if(lerOrigem() !== paginaAtual){ return; }
    var y = null;
    try { y = sessionStorage.getItem(CHAVE + "-rolagem"); sessionStorage.removeItem(CHAVE + "-rolagem"); } catch(e){}
    gravarOrigem(null);
    if(y !== null){
      var destino = parseFloat(y);
      window.scrollTo(0, destino);
      // Repete após o layout final (fontes, sumário e imagens podem deslocar a página)
      setTimeout(function(){ window.scrollTo(0, destino); }, 150);
    }
  }
  if(document.readyState === "complete"){ restaurarPosicao(); }
  else { window.addEventListener("load", restaurarPosicao); }
  window.addEventListener("pageshow", function(ev){ if(ev.persisted){ restaurarPosicao(); } });

  // Fora do apêndice e fora da origem (o leitor seguiu para outra página): a marca expira,
  // para que "Voltar à leitura" nunca leve a uma página intermediária
  if(!document.querySelector(".gl-voltar") && lerOrigem() && lerOrigem() !== paginaAtual){
    gravarOrigem(null);
  }

  // 4. No apêndice: mostra "Voltar à leitura" só quando o leitor veio de um termo marcado.
  //    O retorno usa o histórico, para o navegador restaurar a posição de leitura.
  var controles = document.querySelectorAll(".gl-voltar");
  var origem = lerOrigem();
  if(controles.length && origem && origem !== paginaAtual && history.length > 1){
    controles.forEach(function(p){
      p.hidden = false;
      var link = p.querySelector("a");
      link.href = origem;
      link.addEventListener("click", function(ev){
        ev.preventDefault();
        history.back();
      });
    });
  }
})();
