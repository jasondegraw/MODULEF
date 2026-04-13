      integer function mxchmp(ptf,pot)
      integer ptf,pot
c     renvoie le nombre maxi de champs des solutions affichables dans la fenetre ptf
c      si pot=0 solutions reelement affichables
c      si pot=1 solutions potentielement affichables
       include 'td2d.ins'
c ======================================================================
      integer ptoc,ptso,nbso

      mxchmp=0
      if(ptf.le.0)return
      ptoc=ptocc(ptf)
1     continue
      if(ptoc.gt.0)then
         do nbso=1,3
           ptso=ptsolu(nbso,ptoc)
           if(ptso.gt.0.)then
             if( pot.eq.0.and.itrsdb(nbso,ptf).ne.no_interprete
     +       .or.pot.eq.1)then
               if(typage(ptso).eq.solu_som)then
                 mxchmp=max(mxchmp,nbcobj(ptso))
               elseif(typage(ptso).eq.solu_elm)then
                 mxchmp=max(mxchmp,nbcobj(ptso))
               endif
             endif
           endif
         enddo
         ptoc=nxtocc(ptoc)
         goto 1    
       endif
      end
