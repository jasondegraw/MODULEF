      subroutine modulf(ptbut)
      integer ptbut
c     trace le sigle modulef sur un ecran
      include 'boutons.ins'
c ======================================================================
      integer nbc
      real h

      if(typbut(ptbut).ne.tecran)then
        return
      endif
      nbc=13
      h=min((xycm(2,ptbut)-xycm(1,ptbut))/nbc,0.7)
      if(h.le.0.18)nbc=5
      call drw3tx(h,0.,0)
      call ctrtxt(1.,0.)
      call setcol(1.,1.,1.)
      call txtsrn('INRIA-MODULEF',nbc,xycm(2,ptbut),xycm(3,ptbut))
      call ctrtxt(0.,1.)
      call setcol(0.,0.,0.)
      call txtsrn('INRIA-MODULEF',nbc,xycm(1,ptbut),xycm(4,ptbut))
      end
