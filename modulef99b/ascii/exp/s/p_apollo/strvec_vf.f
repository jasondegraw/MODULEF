      subroutine strvec_vf ( inbuf, ioutbf, len )
c
      integer*2  inbuf(1), ioutbf(1)
      integer*4 i,len
c
      do i=1,len
         ioutbf(i) = inbuf(2*i)
      enddo
c
      return
      end
