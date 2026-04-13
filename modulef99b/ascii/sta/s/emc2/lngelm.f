      real function lngelm(i)
      integer i
c
c     lngelm = longueur de l'element i
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external longsp
      real     longsp
 
      if(bd(0,i).eq.segmen)then
        lngelm=sqrt((bd(3,i)-bd(1,i))**2
     +             +(bd(4,i)-bd(2,i))**2)
      elseif(bd(0,i).eq.arc)then
        lngelm=sqrt((bd(3,i)-bd(1,i))**2
     +             +(bd(4,i)-bd(2,i))**2)*abs(bd(5,i))
      elseif(bd(0,i).eq.spline)then
        lngelm=longsp(i)
      else
        print*,'LNGELM:TYPE INCONNUE:',bd(0,i),' LONGUEURE=0'
        lngelm=0.
      endif
      return
      end
