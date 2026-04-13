      subroutine xtrefe(tab,n)
c     enumere les sous domaines dans fmark
      include 'td2d.ins'
      include 'bds.ins'
      integer tab(maxref),n
      external aldysz
      integer aldysz
c ======================================================================
      integer ptoc,pto
               
      if(fmark.le.0)return
      ptoc=ptocc(fmark)
      if(ptoc.le.0)return
1     continue
      if(ptoc.gt.0)then
         pto=ptobj(ptoc)
         if(pto.gt.0)then
c          si la longueur du tableau n'est pas nulle
           if(aldysz(m,adrefe(pto)).gt.0)then
             call trxref(tab,n,m(adtyp(pto))
     +                    ,m(adrefe(pto)),m(adreff(pto)),nbeobj(pto))
           endif
         endif
         ptoc=nxtocc(ptoc)
         goto 1    
       endif
      end

