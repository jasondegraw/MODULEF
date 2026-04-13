      subroutine ini404
       include 'td2d.ins'
       include 'lgparam.ins'
       external pticod
       integer pticod
c ======================================================================
      if(fmark.le.0)return
      if(drwtra(fmark).eq.continue)then
        call setitm(pticod(type_trait_voir),'Continue')
      elseif(drwtra(fmark).eq.pointille)then
        call setitm(pticod(type_trait_voir),'Pointille')
      elseif(drwtra(fmark).eq.tirete)then
        call setitm(pticod(type_trait_voir),'Tirete')
      elseif(drwtra(fmark).eq.mixte)then
        call setitm(pticod(type_trait_voir),'Mixte')
      elseif(drwtra(fmark).eq.transparent)then
        call setitm(pticod(type_trait_voir),'Transparent')
      endif
      end
