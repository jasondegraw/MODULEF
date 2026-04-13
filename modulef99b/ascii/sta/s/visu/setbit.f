      subroutine setbit(i,mot,bit)
      integer i,mot,bit
c     force le ieme bit de mot a la valeur bit
      include 'td2d.ins'
c================================================================
c      integer mask(0:31)          ! masqs valant 2**i ( pour setbit) 
c      integer nmask(0:31)         ! masqs valant not(mask) ( pour setbit) 
      
cc     mask31
c      do j=0,31
c        mask(j)=2**i
c        nmask(j)=not(mask(j))
c      enddo

      if(bit.eq.0)then
        mot=iand(mot,nmask(i))
      else
        mot=ior(mot,mask(i))
      endif
      end

