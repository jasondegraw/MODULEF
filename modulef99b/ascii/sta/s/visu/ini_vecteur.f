      subroutine ini_vecteur
      include 'td2d.ins'
      external pticod
      integer pticod
c ======================================================================

      call commen('INI_VECTEUR')
c      print*,'INI VECTEUR'
      if(fmark.le.0)then
        call instxt(outfil,
     +  'ERREUR: INI_VECTEUR: PAS DE FENETRE MARQUEE: ABANDON')         #FR
c    +  'ERREUR: INI_VECTEUR: NO MARKED WINDOW: WE LEAVE')              #GB
        call afftxt(outfil)
        call dring
        return
      endif
      pskxyz=0   ! init pointeur pile des xyz 
      pstktx=0
      if(drwvct(fmark).eq.continue)then
        call setitm(pticod(type_trait_vecteur),'Continu')
      elseif(drwvct(fmark).eq.pointille)then
        call setitm(pticod(type_trait_vecteur),'Pointille')
      elseif(drwvct(fmark).eq.tirete)then
        call setitm(pticod(type_trait_vecteur),'Tirete')
      elseif(drwvct(fmark).eq.mixte)then
        call setitm(pticod(type_trait_vecteur),'Mixte')
      elseif(drwvct(fmark).eq.transparent)then
        call setitm(pticod(type_trait_vecteur),'Transparent')
      endif
      call valcur(pticod(valeur_vecteur),cofvct(fmark))
      call valcur(pticod(echelle_vecteur),float(echvct(fmark)))
      call valcur(pticod(cof_lgn_vect),coflgv(fmark))
      call valcur(pticod(ech_lgn_vect),float(echlgv(fmark)))
      if(typvct(fmark).eq.normale)then
        call setitm(pticod(choix_fleche),'Normale')
      elseif(typvct(fmark).eq.conique)then
        call setitm(pticod(choix_fleche),'Conique')
      elseif(typvct(fmark).eq.prismatique)then
        call setitm(pticod(choix_fleche),'Prismatique')
      endif
      call bonoff(pticod(ligne_courant2),.false.)
      call bonoff(pticod(pt_critic),crivct(fmark))
      end
