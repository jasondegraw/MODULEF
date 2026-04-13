      subroutine prmv1(mat,v1)
      real v1(3),mat(3,3)
c     V1=V1*MAT
        
      integer k,l
      real ptp1(3)

      do  k=1,3
        ptp1(k)=0.
        do l=1,3
          ptp1(k)=ptp1(k)+mat(k,l)*v1(l)
        enddo
      enddo
      do l=1,3
        v1(l)=ptp1(l)
      enddo
      end
