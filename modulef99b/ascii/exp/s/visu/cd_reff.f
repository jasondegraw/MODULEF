      subroutine cd_reff(reffc,reff)
      integer reffc(2),reff(10)
c     code reff(1:10) dans reffc(1:2)
      integer i,k,xreffc(2)

      xreffc(1)=0
      do i=1,5
        if(reff(i).ne.0)then
          k=min(abs(reff(i)),63)
          xreffc(1)=xreffc(1)+k*(64**(i-1))
        endif
      enddo
      xreffc(2)=0
      do i=1,5
        if(reff(i+5).ne.0)then
          k=min(abs(reff(i+5)),63)
          xreffc(2)=xreffc(2)+k*(64**(i-1))
        endif
      enddo
      reffc(1)=xreffc(1)
      reffc(2)=xreffc(2)
      end

