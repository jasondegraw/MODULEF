      subroutine inquot(in,out,lout)
      character *(*) in,out
      integer lout
c
c     inquot =  la chaine in entre quote
c
      integer lin,i
 
      lin=len(in)
      lout=1
      out(1:2)=''''
      do 1 i=1,lin
        if(in(i:i).ne.'''')then
          lout=lout+1
          out(lout:lout)=in(i:i)
        else
          lout=lout+1
          out(lout:lout)=in(i:i)
          lout=lout+1
          out(lout:lout)=in(i:i)
        endif
1     continue
      lout=lout+1
      out(lout:lout)=''''
      return
      end
