      subroutine prmv3(mat,v1,v2,v3)
      real v1(3),v2(3),v3(3),mat(3,3)
c     V1=V1*MAT
c     V2=V2*MAT
c     V3=V3*MAT
        
      integer k,l
      real ptp1(3),ptp2(3),ptp3(3)

      do  k=1,3
        ptp1(k)=0.
        ptp2(k)=0.
        ptp3(k)=0.
        do l=1,3
          ptp1(k)=ptp1(k)+mat(k,l)*v1(l)
          ptp2(k)=ptp2(k)+mat(k,l)*v2(l)
          ptp3(k)=ptp3(k)+mat(k,l)*v3(l)
        enddo
      enddo
      do l=1,3
        v1(l)=ptp1(l)
        v2(l)=ptp2(l)
        v3(l)=ptp3(l)
      enddo
      end
