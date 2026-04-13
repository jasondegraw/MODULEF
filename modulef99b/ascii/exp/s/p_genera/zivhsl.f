      subroutine zivhsl(hin,sin,lin,hout,sout,lout)
      real hin,sin,lin,hout,sout,lout
c     calcule la couleur inverse de hin,sin,lin  et la sort dans
c       hout,sout,lout
c     c'est a dire la couleur ayant le plus grand constraste avec
c       hin,sin,lin
 
      if(hin.lt.0.5)then
        hout=hin+0.5
      else
        hout=hin-0.5
      endif
      if(sin.lt.0.5)then
        sout=1.-2.*sin
      else
        sout=2.-2*sin
      endif
      if(lin.lt.0.5)then
        lout=1.-2.*lin
      else
        lout=2.-2*lin
      endif
      end
