      subroutine aff_equa(pt)
      integer pt
      include 'td2d.ins'
c ======================================================================
      integer j,k,l
      character*3 tab(4)
      character*80 buf

      data tab /'*X+','*Y+','*Z+','=0.'/
               
      if(dimfen(fmark).eq.3)then
        call instxt(pt,'L''equation du plan est:')                      #FR
c       call instxt(pt,'The equation of the plan is:')                  #GB
      elseif(dimfen(fmark).eq.2)then
        call instxt(pt,'L''equation de la droite est:')                 #FR
c       call instxt(pt,'The equation of the line is:')                  #GB
      endif
      buf(1:1)=' '
      l=1
      do k=1,dimfen(fmark)+1
        if(k.ne.dimfen(fmark)+1.and.planco(k,fmark).eq.1.)then
          buf(l+1:)=tab(k)
          buf(l+1:l+1)=' '   ! suprime * 
          l=l+3
        elseif(planco(k,fmark).gt.0.)then
          write(buf(l+1:),'(1P,G11.4,A)')planco(k,fmark),tab(k)
          l=l+11+3
        elseif(k.ne.dimfen(fmark)+1.and.planco(k,fmark).eq.-1.)then
          buf(l:)='-'//tab(k)
          buf(l+1:l+1)=' '   ! suprime * 
          l=l+3
        elseif(planco(k,fmark).lt.0.)then
          write(buf(l:),'(1P,G11.4,A)')planco(k,fmark),tab(k)
          l=l+11+3-1
        endif
      enddo
      if(planco(dimfen(fmark)+1,fmark).ne.0.)then
        buf(l-2:)='=0'
        l=l+1
      else
        buf(l:)='=0'
        l=l+1
      endif
c     ellimine les blancs et les 0 multiples
      j=0      
      do k=1,l
        if(buf(k:k).eq.'0'.and.buf(k+1:k+1).eq.'0')then
          buf(k:k)=' '
        endif
        buf(k-j:k-j)=buf(k:k)
        if(buf(k:k).eq.' ')then
          j=j+1
        endif
      enddo
      l=l-j
      call instxt(pt,buf(1:l))
      call afftxt(pt)
      end
