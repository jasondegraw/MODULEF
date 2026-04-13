      subroutine lstrgl (lsttri,mxltr,ntri,jsom,jtri)
      include 'emc2_commons.ins'
      integer mxltr,lsttri(mxltr),ntri,jtri,jsom
      integer p3(3),i,t,tt,sens,t1
      data p3/2,3,1/
      ntri = 0
      if(jsom.ne.0) then
         sens = 1
         t = jtri
         tt = t
1010     continue
         ntri = ntri + 1
         if(ntri.le.mxltr) then
           lsttri(ntri) = t
         endif
1020     continue
         t1 = t
         do 1030 i=1,3
          if(nsea(i,t).eq.jsom) then
            if(sens.eq.1) then
              t = nsea(i+3,t)
            elseif(sens.eq.-1) then
              t = nsea(3+p3(p3(i)),t)
            endif
            if(t.gt.0) then
              t = t/8
            elseif(t.lt.0) then
               if(.not.fissur(refa(-t))) then
                 if(areadj(1,-t)/8.eq.t1) then
                   t = areadj(2,-t)/8
                 else
                   t = areadj(1,-t)/8
                 endif
               endif
            endif
            if(t.le.0) then   
              sens = -sens
              t = tt
              if(sens.eq.-1) then
c                print *,' le triangle change de sens '
                goto 1020
              endif
              goto 1040
            endif
            if(t.eq.tt) goto 1040
            goto 1010
          endif
1030     continue
       endif
1040   continue
c      print *,' le nombre de voisins du sommet ',jsom,' est :',ntri
c      print *,(lsttri(i),i=1,ntri)
       if(mxltr.lt.ntri) then
         call scrtch(' TROPS DE SOMMETS VOISINS D''UN SOMMET')
         ntri = 0
       endif
       end
