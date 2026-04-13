      subroutine ini_deforme
       include 'td2d.ins'
      external pticod
      integer pticod
c ======================================================================

      call commen('INI_DEFORME')
c      print*,'INI DEFORME'
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: INI_DEFORME: PAS DE FENETRE MARQUEE: ABANDON')           #FR
c    +'ERREUR: INI_DEFORME: NO MARKED WINDOW: WE LEAVE')                #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(drwdef(fmark).eq.continue)then
        call setitm(pticod(type_trait_def),'Continu')
      elseif(drwdef(fmark).eq.pointille)then
        call setitm(pticod(type_trait_def),'Pointille')
      elseif(drwdef(fmark).eq.tirete)then
        call setitm(pticod(type_trait_def),'Tirete')
      elseif(drwdef(fmark).eq.mixte)then
        call setitm(pticod(type_trait_def),'Mixte')
      elseif(drwdef(fmark).eq.transparent)then
        call setitm(pticod(type_trait_def),'Transparent')
      endif
      call valcur(pticod(coef_deformation),cofdef(fmark))
      call valcur(pticod(ech_deformation),float(echdef(fmark)))
      end
