      subroutine invers(iad)
      integer iad
c     inverse l'element d'adresse iad
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer i,pt
      real dx,dy
 
         if(bd(0,iad).eq.arc)then
           dx=bd(3,iad)-bd(1,iad)
           dy=bd(4,iad)-bd(2,iad)
           bd(3,iad)=bd(1,iad)+dx*cos(bd(5,iad)) - dy*sin(bd(5,iad))
           bd(4,iad)=bd(2,iad)+dx*sin(bd(5,iad)) + dy*cos(bd(5,iad))
           bd(5,iad)=-bd(5,iad)
         elseif(bd(0,iad).eq.segmen)then
           dx=bd(1,iad)
           bd(1,iad)=bd(3,iad)
           bd(3,iad)=dx
           dy=bd(2,iad)
           bd(2,iad)=bd(4,iad)
           bd(4,iad)=dy
         elseif(bd(0,iad).eq.spline)then
           pt=bd(2,iad)
           bd(2,iad)=nrever(pt)
         endif
c        on inverse le numero de ref
         i=nuref(gauche,iad)
         nuref(gauche,iad)=nuref(droit,iad)
         nuref(droit,iad)=i
c        on inverse les numeros de ref des extremitees
         i=nuref1(gauche,iad)
         nuref1(gauche,iad)=nuref2(droit,iad)
         nuref2(droit,iad)=i
         i=nuref2(gauche,iad)
         nuref2(gauche,iad)=nuref1(droit,iad)
         nuref1(droit,iad)=i
c        on inverse la raison
         if(raison(iad).le.0.)then
           raison(iad)=1.
         endif
         raison(iad)=1./raison(iad)
      return
      end
