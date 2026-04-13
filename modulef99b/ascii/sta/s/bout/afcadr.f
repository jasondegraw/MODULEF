      subroutine afcadr(ptbut)
      integer ptbut
c     affiche un bouton de type "cadr"
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
c ======================================================================
      integer colfnd,coltxt

      if(.not.affic(ptbut))return
      call clip(.false.)
      call colbut(ptbut,colfnd,coltxt)
      call draw3(0) 
      if(desbut(ptbut))then
        call drwbut(xycm(1,ptbut),coltxt,mince,epais)
      else
        call drwbut(xycm(1,ptbut),coltxt,mince,mince)
      endif
      end



