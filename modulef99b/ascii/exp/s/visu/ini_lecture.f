      subroutine ini_lecture
       include 'td2d.ins'
      external pticod
      integer pticod
c ======================================================================
      character*64 nommn(8)
      integer lmn(8),n

      call commen('INI_LECTURE')
c      print*,'INI LECTURE'
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: INILECTURE: PAS DE FENETRE MARQUEE: ABANDON')            #FR
c    +'ERREUR: INILECTURE: NO MARKED WINDOW: WE LEAVE')                 #GB
        call afftxt(outfil)
        call dring
        return
      endif
      ptoutbd=pticod(outbd)
      ptoutocc=pticod(outocc)
      pstktx=0   ! init pointeur pile des textes
      if(ptoutocc.le.0)return
      n=8
      call inqstk('fmenus',nommn,lmn,n)
      if(nommn(n)(1:lmn(n)).ne.'lecture')then 
        return
      endif
c     mise a jour de l'ecran de control
      call lister_obj(ptoutbd)
      end
