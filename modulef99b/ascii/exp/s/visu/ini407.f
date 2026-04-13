      subroutine ini407
       include 'td2d.ins'
       external pticod
       integer pticod
c ======================================================================
      character*16 buf
      integer k

      if(fmark.le.0)return
      if(typtra(fmark).eq.aucun)then
        return
      elseif(typtra(fmark).eq.numeros)then
        k=1
      elseif(typtra(fmark).eq.references)then
        k=2
      endif
      if(numtra(k,fmark).eq.noeuds)then
        call setitm(pticod(trace_voir),'Noeuds')
      elseif(numtra(k,fmark).eq.aretes)then
        call setitm(pticod(trace_voir),'Aretes')
      elseif(numtra(k,fmark).eq.sous_dom)then
        call setitm(pticod(trace_voir),'Sous-Dom')
      elseif(numtra(k,fmark).eq.faces)then
        call setitm(pticod(trace_voir),'Faces')
      elseif(numtra(k,fmark).eq.tout)then
        call setitm(pticod(trace_voir),'Tout')
      elseif(numtra(k,fmark).le.0)then
        write(buf(1:9),'(i9)')abs(numtra(k,fmark))
        call setitm(pticod(trace_voir),'De Numero:\\'//buf(1:9))
      endif
      end
