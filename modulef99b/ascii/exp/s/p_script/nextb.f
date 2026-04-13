      integer function nextb(buf)
      character*(*) buf
c     renvoie la position du blanc suivant ou len(buf)+1 si on est en
c       fin de buf
 
      integer i
 
      do 1 i=1,len(buf)
      nextb=len(buf)+1
        if(buf(i:i).eq.' ')then
          nextb=i
          return
        endif
1     continue
      end
