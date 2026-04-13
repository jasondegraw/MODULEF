      subroutine zgpack(buf,l)
      character*(*) buf
      integer l
c     retire les blancs de debut et de fin
      integer i,k
     
      k=0 
      l=len(buf)
      do i=1,l
        buf(i-k:i-k)=buf(i:i)
        if(buf(i:i).eq.' ')then
          k=k+1
        endif
      enddo
      l=l-k
      if(l.eq.0)then
        buf(1:1)=' '
        l=1
      endif
      end
