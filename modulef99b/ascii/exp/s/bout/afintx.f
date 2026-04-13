      subroutine afintx(ptbut)
      integer ptbut
c     affiche un bouton de type "intxt"
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
c ======================================================================
      integer colfnd,coltxt,nbcmax
      real x,y
      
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
      call ligh3(-1,-1,coltxt)
      call ctrtxt(0.,0.)
      call drw3tx(siztxt(ptbut),0.,0)
      x=xycm(1,ptbut)+siztxt(ptbut)*intrlg
cx      y=xycm(3,ptbut)+(intrlg-1.)*(xycm(4,ptbut)-xycm(3,ptbut))
      y=xycm(3,ptbut)+(intrlg-1.)*siztxt(ptbut)
      nbcmax=(xycm(2,ptbut)-xycm(1,ptbut))/siztxt(ptbut)
      nbcmax=max(min(nbcmax,litem(ptbut)),1)
      call txtsrn(item(ptbut)(1:nbcmax), nbcmax ,x,y )
      end           
