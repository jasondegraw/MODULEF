      subroutine afbut(ptbut)
      integer ptbut
c     affiche un bouton de type "but"
c     en in:
c       ptbut = pointeur sur bouton
      include 'boutons.ins'
c ======================================================================
      integer colfnd,coltxt
      
      if(ptbut.le.0)then
        return
      endif
      if(.not.affic(ptbut))return
      call clip(.false.) 
      call colbut(ptbut,colfnd,coltxt)
      if(appear(ptbut).eq.0)then ! normale 
        if(desbut(ptbut))then
          call draw3(0) ! trait continu 
        else
          call draw3(2) ! trait pointille 
        endif
        call debfac(0)
          call drwbut(xycm(1,ptbut),colfnd,mince,mince)
        call finfac
c        call update
        call drwbut(xycm(1,ptbut),coltxt,epais,mince)
        call thick(mince)
      elseif(appear(ptbut).eq.1)then ! rectangulair 
        call thick(mince)
        if(desbut(ptbut))then
          call draw3(0) ! trait continu 
        else
          call draw3(2) ! trait pointille 
        endif
        call debfac(0)
          call drwrec(ptbut,colfnd)
        call finfac
c        call update
        call drwrec(ptbut,coltxt)
      elseif(appear(ptbut).eq.2)then ! sans entourage 
        if(desbut(ptbut))then
          call ligh3(-1,-1,coltxt)
          call thick(mince)
          call draw3(0) ! trait continu 
        else
          call ligh3(-1,-1,colfnd)
          call thick(epais)
          call draw3(2) ! trait pointille 
          call linsrn(xycm(1,ptbut),xycm(3,ptbut)
     +           ,xycm(2,ptbut),xycm(4,ptbut))
          call linsrn(xycm(2,ptbut),xycm(3,ptbut)
     +           ,xycm(1,ptbut),xycm(4,ptbut))
        endif
      endif
      call txtbut(ptbut,item(ptbut),litem(ptbut)
     +                 ,xycm(1,ptbut),xycm(2,ptbut)
     +                 ,xycm(3,ptbut),xycm(4,ptbut))
      end



