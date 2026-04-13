      subroutine compress(tas,nba)
      integer nba,tas(nba)

      integer i,k
                 
      if(nba.le.1)return
      call heapi(tas,nba)
      k=0   
      do i=2,nba
       tas(i-k)=tas(i)
       if(tas(i-k-1).eq.tas(i-k))then
          k=k+1
       endif
      enddo
      nba=nba-k
      end
