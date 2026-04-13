      integer function hcodf(p,n,nhcod)
      integer n,p(n),nhcod
c=====================================================================================
      integer i

      hcodf=0
      do i=1,n
        hcodf=hcodf+p(i) 
      enddo
      hcodf=mod(hcodf,nhcod)
      end
