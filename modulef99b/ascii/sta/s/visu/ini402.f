      subroutine ini402
       include 'td2d.ins'
       include 'lgparam.ins'
       external pticod
       integer pticod
c ======================================================================   
      if(fmark.le.0)return
      if(qvoir(fmark).eq.faces_vues)then
        call setitm(pticod(voir_quoi),'Faces vues')
      elseif(qvoir(fmark).eq.faces_cachees)then
        call setitm(pticod(voir_quoi),'Faces cachees')
      elseif(qvoir(fmark).eq.peau_traits)then
        call setitm(pticod(voir_quoi),'Peau Traits')
      elseif(qvoir(fmark).eq.pas_peau)then
        call setitm(pticod(voir_quoi),'Pas peau')
      endif
      end
