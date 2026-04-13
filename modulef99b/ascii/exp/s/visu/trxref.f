      subroutine trxref(tab,n,typ,refe,reff,nbe)
      include 'td2d.ins'
      integer n,tab(maxref)
      integer nbe,typ(nbe),refe(nbe),reff(2,nbe)
c     enumere les sous domaines de l'objet
c ======================================================================
      integer i,refff(10),refft,nuf
                 
      do i=1,nbe
        if(n.ge.maxref-4)then
          call compress(tab,n)
          if(n.ge.maxref-4)then
            return
          endif
        endif
        n=n+1
        tab(n)=refe(i)
        if(typ(i).eq.tetraedre)then
          call dc_reff(reff(1,i),refff)   ! decodage des reff
          do nuf=1,4
            refft=refff(6+nuf)       ! numero de reference de la face nuf
            if(refft.ne.0)then
              n=n+1
              tab(n)=refft
            endif
          enddo
        endif
      enddo
      call compress(tab,n)
      end
