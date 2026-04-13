      subroutine trxiso(dim,nb,nbc,solut)
      integer dim,nb,nbc
      real solut(nbc,nb)
c     calcul vmiso et vmaso de la solution 
       include 'td2d.ins'
c ======================================================================
      integer i,j

      do i=1,nb
        do j=1,nbc
          vmiso(fmark)=min(vmiso(fmark),solut(j,i))
          vmaso(fmark)=max(vmaso(fmark),solut(j,i))
        enddo
      enddo
c      print*,'trxiso: vmiso=',vmiso(fmark)
c      print*,'trxiso: vmaso=',vmaso(fmark)
      end

