      subroutine carsph(obs,pvu,obsph,verti)
      real obs(3),obsph(3),pvu(3)
      integer verti
c     Converti cartesiennes obs (x,y,z) 
c           en spheriques obsph (a/ox, e/xoy, distance).
c    IN:
c      obs: observateur en cartesiennes (x,y,z)
c      pvu: point regarde (x,y,z)
c      verti: verticale 1=ox, 2=oy, 3=oz
c    OUT:
c      obsph: observateur en spheriques (angle/ox, angle/xoy, distance).
      external atang
      real atang
c======================================================================
      integer ix,iy,iz
      integer next3(3)
      data next3/2,3,1/

      iz=min(max(verti,1),3)
      ix=next3(iz)
      iy=next3(ix)
 
      obsph(1)=atang(obs(iy)-pvu(iy),obs(ix)-pvu(ix))
      obsph(2)=atang(obs(iz)-pvu(iz)
     +       ,sqrt((obs(ix)-pvu(ix))**2+(obs(iy)-pvu(iy))**2))
      obsph(3)=sqrt((obs(ix)-pvu(ix))**2+(obs(iy)-pvu(iy))**2
     +             +(obs(iz)-pvu(iz))**2)
      end        
