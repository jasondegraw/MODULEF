      subroutine ini_decor2
       include 'td2d.ins'
      external pticod 
      integer pticod 
c ======================================================================
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: INI_DECOR2: PAS DE FENETRE MARQUEE: ABANDON')            #FR
c    +'ERREUR: INI_DECOR2: NO MARKED WINDOW: WE LEAVE')                 #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(typcom.eq.continue)then
        call setitm(pticod(c_type),'Continu')
      elseif(typcom.eq.pointille)then
        call setitm(pticod(c_type),'Pointille')
      elseif(typcom.eq.tirete)then
        call setitm(pticod(c_type),'Tirete')
      elseif(typcom.eq.mixte)then
        call setitm(pticod(c_type),'Mixte')
      elseif(typcom.eq.transparent)then
        call setitm(pticod(c_type),'Transparent')
      endif
      end      
