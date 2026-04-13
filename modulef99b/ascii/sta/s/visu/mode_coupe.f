      subroutine mode_coupe
c     modifie le mode d'affichage de la coupe  
       include 'td2d.ins'
       external pticod
       integer pticod
c ======================================================================
c      print*,'mode_coupe'
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: MODE_COUPE: PAS DE FENETRE MARQUEE: ABANDON')             #FR
c    +'ERREUR: MODE_COUPE: NO MARKED WINDOW: WE LEAVE')                  #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(modcut(fmark).eq.opaque_cut)Then
        modcut(fmark) =transpar_cut
        call setitm(pticod(aff_coupe),'Coupe transparente')
        call bactiv(pticod(gen_section),.false.)
      elseif(modcut(fmark).eq.transpar_cut)then
        modcut(fmark)=section_cut
        call setitm(pticod(aff_coupe),'Section')
        call bactiv(pticod(gen_section),.true.)
      elseif(modcut(fmark).eq.section_cut)then
        modcut(fmark)=opaque_cut
        call setitm(pticod(aff_coupe),'Coupe opaque')
        call bactiv(pticod(gen_section),.false.)
      endif
      end
