      subroutine ini_decor1
       include 'td2d.ins'
      external pticod 
      integer pticod 
c ======================================================================
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: INI_DECOR1: PAS DE FENETRE MARQUEE: ABANDON')            #FR
c    +'ERREUR: INI_DECOR1: NO MARKED WINDOW: WE LEAVE')                 #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(chxcom.eq.ctext)then
        call setitm(pticod(c_choix),'Edition de: TEXTES')
      elseif(chxcom.eq.ctrait)then
        call setitm(pticod(c_choix),'Edition de: TRAITS')
      elseif(chxcom.eq.ccad)then
        call setitm(pticod(c_choix),'Edition de: CADRES')
      elseif(chxcom.eq.ciso)then
        call setitm(pticod(c_choix),'Trace DEGRADE ISOVALEURS')
      elseif(chxcom.eq.caxe)then
        call setitm(pticod(c_choix),'Trace d''AXES')
      endif
      end
