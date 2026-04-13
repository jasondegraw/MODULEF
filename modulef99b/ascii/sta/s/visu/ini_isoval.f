      subroutine ini_isoval
       include 'td2d.ins'
      external pticod
      integer pticod
c ======================================================================
      character*64 nommn(8)
      integer lmn(8),n

      call commen('INI_ISOVAL')
c      print*,'INI ISOVAL'
      ptiso=0
      ptbiso=0
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: INI_ISOVAL: PAS DE FENETRE MARQUEE: ABANDON')            #FR
c    +'ERREUR: INI_ISOVAL: NO MARKED WINDOW: WE LEAVE')                 #GB
        call afftxt(outfil)
        call dring
        return
      endif
      call ini_iso5
      call valcur(pticod(nb_isos),float(nbiso(fmark)))
      call ini_iso1
      call ini_iso2
      call ini_iso4
      call ini_iso6
      n=8
      call inqstk('fmenus',nommn,lmn,n)
      if(nommn(n)(1:lmn(n)).ne.'isovaleurs')then 
        return
      endif
c     mise a jour de l'ecran de control
      call ctrl_iso
      end

