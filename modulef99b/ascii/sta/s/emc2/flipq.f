      subroutine flipq(flipc)
      integer flipc
c
      include 'emc2_commons.ins'
c
      logical ffac
 
c      print*,'flipq: flip_flop_calculette',flipc
      call inqfac(ffac)
      if(flipc.eq.0)then
c       on passe en fonction
        flipc=1
        acmenu(mxmenu)=.false.
        acmenu(mxmenu-1)=.true.
        if(.not.ffac)then
c         tektro ou device sans effacement selectif
          call clean
c         affichage des menus et des differents cadres
          call afmenu(0)
c         affichage de la zone reservee
          call afcalc
          call afetat
          call affich
        else
          call noirci(fmenu(1,mxmenu))
          call afmenu(mxmenu-1)
        endif
      else
c       on passe en numerique
        flipc=0
        acmenu(mxmenu)=.true.
        acmenu(mxmenu-1)=.false.
        if(.not.ffac)then
c         tektro ou device sans effacement selectif
          call clean
c         affichage des menus et des differents cadres
          call afmenu(0)
c         affichage de la zone reservee
          call afcalc
          call afetat
          call affich
        else
          call noirci(fmenu(1,mxmenu-1))
          call afmenu(mxmenu)
        endif
      endif
      return
      end
