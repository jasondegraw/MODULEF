      real function dtc1c2(c1,c2)
      real c1(0:3),c2(0:3)
c
c     retourne la distance entre c1 et c2
c
      include 'emc2_cr8.ins'
c
      real d
c
      if(c1(0).eq.vide.or.c2(0).eq.vide)then
        dtc1c2=0.
      elseif(c1(0).ge.point)then
        if(c2(0).ge.point)then
c         c1 et c2 sont des cercles
          d=sqrt((c1(1)-c2(1))**2+(c1(2)-c2(2))**2)
          dtc1c2=abs( abs( d-max(c1(0),c2(0)) ) -min(c1(0),c2(0)) )
        else
c         c1 est un cercle et c2 une droite
          d=abs( c2(1)*c1(1)+c2(2)*c1(2)+c2(3))
          dtc1c2=abs(d-c1(0))
        endif
      else
        if(c2(0).ge.point)then
c         c1 est une droite et c2 un cercle
          d=abs(c1(1)*c2(1)+c1(2)*c2(2)+c1(3))
          dtc1c2=abs(d-c2(0))
        else
c         c1 et c2 sont des droites
          if(c1(1).ne.c2(1).or.c1(2).ne.c2(2))then
            dtc1c2=0.
          else
            dtc1c2=abs(c1(3)-c2(3))
          endif
        endif
      endif
      return
      end
