      subroutine printy(string,ptout)
      character*(*) string
      integer ptout
c=============================================================
      integer i,j
                 
      j=min(255,len(string))
      do i=j,1,-1
        if(string(i:i).ne.' ')then
          call instxt(ptout,string(1:i))
          call afftxt(ptout)
          return
        endif
      enddo
      end
