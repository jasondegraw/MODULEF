      subroutine ini_tenseur 
       include 'td2d.ins'
      external pticod
      integer pticod
c ======================================================================
      call commen('INI_TENSEUR')
c      print*,'INI TENSEUR'
      if(fmark.le.0)then
        call instxt(outfil,
     +  'ERREUR: INI_TENSEUR: PAS DE FENETRE MARQUEE: ABANDON')         #FR
c    +  'ERREUR: INI_TENSEUR: NO MARKED WINDOW: WE LEAVE')              #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(drwtsr(fmark).eq.continue)then
        call setitm(pticod(type_trait_tenseur),'Continu')
      elseif(drwtsr(fmark).eq.pointille)then
        call setitm(pticod(type_trait_tenseur),'Pointille')
      elseif(drwtsr(fmark).eq.tirete)then
        call setitm(pticod(type_trait_tenseur),'Tirete')
      elseif(drwtsr(fmark).eq.mixte)then
        call setitm(pticod(type_trait_tenseur),'Mixte')
      elseif(drwtsr(fmark).eq.transparent)then
        call setitm(pticod(type_trait_tenseur),'Transparent')
      endif
      call valcur(pticod(valeur_tenseur),coftsr(fmark))
      call valcur(pticod(echelle_tenseur),float(echtsr(fmark)))
      call valcur(pticod(cof_lgn_tens),coflgt(fmark))
      call valcur(pticod(ech_lgn_tens),float(echlgt(fmark)))
      if(typtsr(fmark).eq.normale)then
        call setitm(pticod(choix_flechet),'Normale')
      elseif(typtsr(fmark).eq.conique)then
        call setitm(pticod(choix_flechet),'Conique')
      elseif(typtsr(fmark).eq.prismatique)then
        call setitm(pticod(choix_flechet),'Prismatique')
      endif
      call bonoff(pticod(ligne_force2),.false.)
      call bonoff(pticod(pt_critict),critsr(fmark))
      end
