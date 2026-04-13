      subroutine ini_com_voir
       include 'td2d.ins'
       external pticod
       integer pticod
c ====================================================================== 
c      print*,'ini_com_voir'
      call commen('INI_COM_VOIR')
      if(fmark.le.0)then
        call instxt(outfil,
     +  'ERREUR: INI_COM_VOIR: PAS DE FENETRE MARQUEE: ABANDON')        #FR
c    +  'ERREUR: INI_COM_VOIR: NO MARKED WINDOW: WE LEAVE')             #GB
        call afftxt(outfil)
        call dring
        return
      endif
      call ini402
      call ini404
      call ini405
      call ini406
      call ini407
      call bonoff(pticod(suround),surnd(fmark))
      call valcur(pticod(coplanaritee),coplan(fmark))
      call valcur(pticod(vshrink),shrink(fmark))
      call valcur(pticod(wshrink),vshrnk(fmark))
      call inisdo
      call inivsd
      end
