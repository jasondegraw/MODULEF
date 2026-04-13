      subroutine ini_iso5
       include 'td2d.ins'
       external pticod
       integer pticod
c ======================================================================
      if(fmark.le.0)return
      if(drwiso(fmark).eq.continue)then
        call setitm(pticod(type_trait_iso),'Continu')
      elseif(drwiso(fmark).eq.pointille)then
        call setitm(pticod(type_trait_iso),'Pointille')
      elseif(drwiso(fmark).eq.tirete)then
        call setitm(pticod(type_trait_iso),'Tirete')
      elseif(drwiso(fmark).eq.mixte)then
        call setitm(pticod(type_trait_iso),'Mixte')
      elseif(drwiso(fmark).eq.transparent)then
        call setitm(pticod(type_trait_iso),'Transparent')
      endif
      end
