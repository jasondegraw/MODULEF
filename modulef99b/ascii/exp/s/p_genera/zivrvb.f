      subroutine zivrvb(rin,vin,bin,rout,vout,bout)
      real rin,vin,bin,rout,vout,bout
c     calcule la couleur inverse de rin,vin,bin et la sort dans
c       rout,vout,bout
c     c'est a dire la couleur ayant le plus grand constraste avec
c       rin,vin,bin
 
      if(rin.lt.0.5)then
        rout=1.-2.*rin
      else
        rout=2.-2*rin
      endif
      if(vin.lt.0.5)then
        vout=1.-2.*vin
      else
        vout=2.-2*vin
      endif
      if(bin.lt.0.5)then
        bout=1.-2.*bin
      else
        bout=2.-2*bin
      endif
      end
