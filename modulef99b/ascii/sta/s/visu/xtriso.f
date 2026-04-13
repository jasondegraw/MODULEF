      subroutine xtriso
c     calcul vmiso et vmaso des solutions  dans fmark
      include 'td2d.ins'
      include 'bds.ins'
c ======================================================================
      integer ptoc,ptso,nbso
         
      if(fmark.le.0)return
      ptoc=ptocc(fmark)
      if(ptoc.le.0)return
      vmiso(fmark)= infini
      vmaso(fmark)=-infini
1     continue
      if(ptoc.gt.0)then
         nbso=1    ! uniquement solution scalaire
           ptso=ptsolu(nbso,ptoc)
           if(ptso.gt.0)then
            if(typage(ptso).eq.solu_som)then
             call trxiso(dimobj(ptso),nbsobj(ptso),nbcobj(ptso)
     +       ,m(adsol(ptso)))
            elseif(typage(ptso).eq.solu_elm)then
             call trxiso(dimobj(ptso),nbeobj(ptso),nbcobj(ptso)
     +        ,m(adsol(ptso)))
            endif
cx             vmiso(fmark)=min(vmiso(fmark),extrem(1,1,ptso))
cx             vmaso(fmark)=max(vmaso(fmark),extrem(2,1,ptso))
           endif
         ptoc=nxtocc(ptoc)
         goto 1    
       endif
       if(vmiso(fmark).eq.infini.or.vmaso(fmark).eq.-infini)then
         vmiso(fmark)=0.
         vmaso(fmark)=1.
       endif
       call initbas(fmark,0)
      end

