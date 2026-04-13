      subroutine pop_fen(mrk)
      logical mrk
c     en in:
c       mrk = true si on marque en plus la fenetre designee
       include 'td2d.ins'
c ======================================================================
      integer i,mem
      logical dessus

c     la fenetre designe est-elle au dessus
      dessus=.true.
      do i=2,nlev
        dessus=dessus.and.levl(i).lt.levl(1)
      enddo
      if(dessus)then   ! la fenetre designee est sur le dessus 
        if(mrk)then   ! dans le cas du marquage , on ne fait rien 
          return
        endif
        mem=stkfen(levl(nlev)) 
        do i=nlev,2,-1
          stkfen(levl(i))=stkfen(levl(i-1))
        enddo
        stkfen(levl(1))=mem
        lev=levl(1)     ! lev = premiere fenetre 
        call afiche(-lev)
      elseif(level.gt.1.and.nlev.gt.1)then
        mem=stkfen(level)
        stkfen(level)=stkfen(lev)
        stkfen(lev)=mem
        levl(1)=level
        nlev=1
        call touch_fen(level)
        lev=levl(1)     ! lev = premiere fenetre 
        call afiche(-level)
      endif
      end
