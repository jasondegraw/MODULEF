      subroutine lgerr (a,i,scan)
       character a*(*),b*256
       integer i,j,scan
       external scan

       b = 'fatal erreur '//a
       i=scan(2,b,i,0.d0)
      end  
