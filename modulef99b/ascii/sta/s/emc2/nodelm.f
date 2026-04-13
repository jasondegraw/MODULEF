      subroutine nodelm(i,nbn)
      integer i,nbn
c
c      affect nbn points (extremitees incluses)
c       a l'element i (peut modifier nbn)
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer pt,pt1
 
      if(i.eq.nil)then
        return
      endif
      call drawad(i,-1)
      nbnode(i)=max(nbn,2)
      if(bd(0,i).eq.arc)then
        if(abs(abs(bd(5,i))-2.*pi).le.epsilo)then
c         arc ferme on force 4 noeuds
          nbnode(i)=max(nbnode(i),4)
        elseif(abs(bd(5,i)).ge.pi-epsilo)then
c         arc d'angle > pi on force 3 noeuds
          nbnode(i)=max(nbnode(i),3)
        endif
      elseif(bd(0,i).eq.spline)then
        pt=car(int(bd(2,i)))
        pt1=car(last(int(bd(2,i))))
        if(sqrt((bd(1,pt1)-bd(1,pt))**2+(bd(2,pt1)-bd(2,pt))**2)
     +    .le.eps)then
c         spline fermee on lui force 4 noeuds
          nbnode(i)=max(nbnode(i),4)
        endif
      endif
      nbn=nbnode(i)
      call drawad(i,0)
      return
      end
