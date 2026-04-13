      subroutine prmp1(mat,p1)
      real p1(3),mat(4,4)
c     P1=P1*MAT
        
      integer k,l
      real ptp1(3)

      do  k=1,3
c       translation
        ptp1(k)=mat(k,4)
        do l=1,3
          ptp1(k)=ptp1(k)+mat(k,l)*p1(l)
        enddo
      enddo
      do l=1,3
        p1(l)=ptp1(l)
      enddo
      end
