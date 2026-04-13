      subroutine refext(j)
      integer j
c
c     elle affecte nureff aux 2 extremitees du jeme element de bd
c     dans le cas de fissure si j>0 a gauche
c                            si j<0 a droite
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer i,cote
 
      i=abs(j)
      call drawad(i,-1)
      if(bd(0,i).eq.arc.or.bd(0,i).eq.segmen.or.bd(0,i).eq.spline)
     +then
        if(fissur(i))then
          if(j.gt.0)then
            cote=gauche
          else
            cote=droit
          endif
          nuref1(cote,i)=nureff
          nuref2(cote,i)=nureff
        else
          nuref1(gauche,i)=nureff
          nuref2(gauche,i)=nureff
          nuref1(droit,i)=nureff
          nuref2(droit,i)=nureff
        endif
      else
        nuref(gauche,i)=nureff
        nuref(droit,i)=nureff
      endif
c     coherence aux 2 extremites
      call coherx(i,1)
      call coherx(i,2)
      call drawad(i,0)
      return
      end
