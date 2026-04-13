      subroutine prmp3(mat,p1,p2,p3)
      real p1(3),p2(3),p3(3),mat(4,4)
c     P1=P1*MAT
c     P2=P2*MAT
c     P3=P3*MAT
        
      integer k,l
      real ptp1(3),ptp2(3),ptp3(3)

      do  k=1,3
c       translation
        ptp1(k)=mat(k,4)
        ptp2(k)=mat(k,4)
        ptp3(k)=mat(k,4)
        do l=1,3
          ptp1(k)=ptp1(k)+mat(k,l)*p1(l)
          ptp2(k)=ptp2(k)+mat(k,l)*p2(l)
          ptp3(k)=ptp3(k)+mat(k,l)*p3(l)
        enddo
      enddo
      do l=1,3
        p1(l)=ptp1(l)
        p2(l)=ptp2(l)
        p3(l)=ptp3(l)
      enddo
      end
