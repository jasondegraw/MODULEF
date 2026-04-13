      subroutine normpl(ptf)
      integer ptf
c     normalise l'equation du plan de coupe
       include 'td2d.ins'
c ======================================================================
      integer i
      real dd

      dd=0.
      do i=1,dimfen(ptf)
        dd=dd+planco(i,ptf)**2
      enddo
      dd=sqrt(dd)
      if(dd.eq.0.)dd=1.
      do i=1,dimfen(ptf)+1
         planco(i,ptf)=planco(i,ptf)/dd
      enddo
      if(dimfen(ptf).eq.3)then
c       puissance de l'observateur
        dd=planco(dimfen(ptf)+1,ptf)
        do i=1,dimfen(ptf)
          dd=dd+planco(i,ptf)*pobs(i,ptf)
        enddo
        if(dd.lt.0.)then ! puissance de l'obs >0 
          do i=1,dimfen(ptf)+1
            planco(i,ptf)=-planco(i,ptf) 
          enddo
        endif
      endif
      end
