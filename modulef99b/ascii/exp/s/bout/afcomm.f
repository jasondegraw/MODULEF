      subroutine afcomm(ptbut)
      integer ptbut
c     affiche un bouton de type "comment"
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
c ======================================================================
      integer colfnd,coltxt

      if(.not.affic(ptbut))return
      call clip(.false.)
      call colbut(ptbut,colfnd,coltxt)
      if(desbut(ptbut))then
        call thick(mince)
      else
        call thick(epais)
      endif
      call ligh3(-1,-1,coltxt)
      call txtbut(ptbut,item(ptbut),litem(ptbut)
     +                 ,xycm(1,ptbut),xycm(2,ptbut)
     +                 ,xycm(3,ptbut),xycm(4,ptbut))
      end



