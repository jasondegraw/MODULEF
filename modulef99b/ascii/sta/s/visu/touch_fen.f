      subroutine touch_fen(i)
      integer i
c     empile les niveaux dans levl des fenetres qui touchent la fenetre de niveau i
       include 'td2d.ins'
c ======================================================================
      real f1(4)
      integer ii,j,ptf
                
      ptf=stkfen(i)
      do j=1,4
        f1(j)=f(j,ptf)
      enddo
      do ii=level,1,-1
        if(ii.ne.i)then
          ptf=stkfen(ii)
          if(  f(2,ptf).gt.f1(1).and.f(1,ptf).lt.f1(2)
     +    .and.f(4,ptf).gt.f1(3).and.f(3,ptf).lt.f1(4))then
            nlev=nlev+1
            levl(nlev)=ii
          endif
        endif
      enddo
      end
