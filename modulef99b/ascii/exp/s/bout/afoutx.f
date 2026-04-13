      subroutine afoutx(ptbut)
      integer ptbut
c     affiche le fond et le cadre d'un bouton de type "outxt"  
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
c ======================================================================
      integer colfnd,coltxt
      real dx,ddx
cx      real dy,hh,rap

      if(ptbut.le.0)then
        return
      endif
      if(.not.affic(ptbut))return
      call colbut(ptbut,colfnd,coltxt)
      if(desbut(ptbut))then
        call draw3(0) ! trait continu 
      else
        call draw3(2) ! trait pointille 
      endif
      call thick(mince) 
      call debfac(0)
       call drwrec(ptbut,colfnd)
      call finfac
c      call update
      call drwrec(ptbut,coltxt)
c     separation de l'ascenceur et du texte
      dx=xycm(2,ptbut)-xycm(1,ptbut)
cx      dy=xycm(4,ptbut)-xycm(3,ptbut)
      ddx= min(dx*rlift,szlift) ! le 1/10ieme de la touche ou 1cm.)
cx      rap= float(nbline(ptbut))/float(memtxt(ptbut))
cx      hh=dy*rap ! hauteur de l'ascenceur 
      call linsrn(xycm(1,ptbut)+ddx,xycm(3,ptbut)
     +           ,xycm(1,ptbut)+ddx,xycm(4,ptbut) )
cx      call drect(xycm(1,ptbut)+dxlift*ddx,xycm(3,ptbut)
cx     +                  ,ddx*(1.-dxlift),hh)
      end
