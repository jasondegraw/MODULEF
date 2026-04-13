      subroutine sphcar(obsph,pvu,obs,verti)
      real obs(3),obsph(3),pvu(3)
      integer verti
c     Converti spheriques obsph (a/ox, e/xoy, distance)
c     en cartesiennes obs (x,y,z) 
c    IN:
c      obsph: observateur en spheriques (angle/ox, angle/xoy, distance).
c      pvu: point regarde (x,y,z)
c      verti: verticale 1=ox, 2=oy, 3=oz
c    OUT:
c      obs: observateur en cartesiennes (x,y,z)
c==============================================================
      integer ix,iy,iz
      double precision dobs1,dobs2

      iz=verti
      ix=mod(iz,3)+1
      iy=mod(iz+1,3)+1
 
      dobs1=obsph(1)
      dobs2=obsph(2)
      obs(ix)=pvu(ix)+obsph(3)*cos(dobs2)*cos(dobs1)
      obs(iy)=pvu(iy)+obsph(3)*cos(dobs2)*sin(dobs1)
      obs(iz)=pvu(iz)+obsph(3)*sin(dobs2)
      end
