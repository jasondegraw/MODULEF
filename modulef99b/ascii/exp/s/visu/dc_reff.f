      subroutine dc_reff(reffc,reff)
      integer reffc(2),reff(10)
c     decode reffc(1:2) dans reff(1:10)
      integer i,j,k,m
      
      if(reffc(1).eq.0.and.reffc(2).eq.0)then
        do i=1,10
          reff(i)=0
        enddo
        return
      endif    
      m=reffc(1)
      do i=5,1,-1
        j=64**(i-1)
        k=m/j
        reff(i)=k
        m=m-k*j
      enddo
      m=reffc(2)
      do i=5,1,-1
        j=64**(i-1)
        k=m/j
        reff(i+5)=k
        m=m-k*j
      enddo
      end

