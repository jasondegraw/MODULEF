      subroutine bsd1d2(d,d1,d2)
      real d(0:5,2),d1(0:3),d2(0:3)
c
c     d = bissectrices de d1 et d2
c     d(*,1) dans le sens de d1 et d2
c     d(*,2) deduite de d(*,1) par une rotation de +90 degres
c
      include 'emc2_cr8.ins'
c
      real p(0:3),norme1,norme2
c
      d(0,1)=vide
      d(0,2)=vide
      d(1,1)= d1(1)+d2(1)
      d(2,1)= d1(2)+d2(2)
      norme1= sqrt((d(1,1)**2 + d(2,1)**2))
      d(1,2)=-d1(1)+d2(1)
      d(2,2)=-d1(2)+d2(2)
      norme2= sqrt((d(1,2)**2 + d(2,2)**2))
      if(norme2.le.eps)then
        d(0,1)=droite
        d(1,1)=d1(1)
        d(2,1)=d1(2)
        d(3,1)=(d1(3)+d2(3))/2.
        return
      elseif(norme1.le.eps)then
        d(0,1)=droite
        d(1,1)=d1(1)
        d(2,1)=d1(2)
        d(3,1)=(d1(3)-d2(3))/2.
        return
      endif
      call itd1d(p,d1,d2)
      if(p(0).eq.vide)then
        return
      endif
      d(0,1)=droite
      d(0,2)=droite
      d(1,1) = d(1,1)/norme1
      d(2,1) = d(2,1)/norme1
      d(1,2) = d(1,2)/norme2
      d(2,2) = d(2,2)/norme2
      d(3,1)=-(p(1)*d(1,1)+p(2)*d(2,1))
      d(3,2)=-(p(1)*d(1,2)+p(2)*d(2,2))
      return
      end
