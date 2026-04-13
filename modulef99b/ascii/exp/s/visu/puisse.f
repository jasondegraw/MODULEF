      real function puisse(ptf,cor,nbs)
      integer ptf,nbs
      real cor(3)
c     puissance du point p1 / plan 
      include 'td2d.ins'
c ======================================================================
      integer k

      puisse=planco(dimfen(ptf)+1,ptf)
      do k=1,dimfen(ptf)
        puisse=puisse+planco(k,ptf)*cor(k)
      enddo
      end
