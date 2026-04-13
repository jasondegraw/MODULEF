      subroutine ini406
       include 'td2d.ins'
       include 'lgparam.ins'
       external pticod
       integer pticod
c ======================================================================
      if(fmark.le.0)return
      if(typtra(fmark).eq.aucun)then
        call setitm(pticod(type_trace_voir),'Aucun\\Numero')
        call bactiv(pticod(trace_voir),.false.)
      elseif(typtra(fmark).eq.references)then
        call setitm(pticod(type_trace_voir),'References')
        call bactiv(pticod(trace_voir),.true.)
      elseif(typtra(fmark).eq.numeros)then
        call setitm(pticod(type_trace_voir),'Numeros')
        call bactiv(pticod(trace_voir),.true.)
      endif
      end
