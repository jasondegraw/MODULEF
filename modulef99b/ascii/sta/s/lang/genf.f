      subroutine genf(dim,nu,vec,adcor)
      integer dim,nu,adcor
      real vec(dim)
c     elle apelle par l'intermediaire de l'interpreteur
c     elle range le vecteur de resutats dans le tableau des coordonnees
      include 'td2d.ins'
      include 'bds.ins'

      integer i

c      print*,' dim=',dim,' nu=',nu,' adcor=',adcor
c     +      ,' val=',(vec(i),i=1,dim)
      do i=1,dim
        xm(adcor+(nu-1)*dim +i-1)=vec(i)
      enddo
      end
