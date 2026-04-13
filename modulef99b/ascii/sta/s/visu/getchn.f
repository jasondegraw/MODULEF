      subroutine getchn(mem,sizmem,stack,mxstk,debstr,finstr,ptstk
     +                ,indir,deb1,fin1,buf,lbuf)
      integer sizmem,mxstk
      character*1 indir
      integer mem(sizmem),stack(mxstk),ptstk,debstr(mxstk),finstr(mxstk)
      integer deb1,fin1,lbuf
      character*(*) buf
         
       integer i,l
            

c       print*,'GETCHN: ptstk=',ptstk
c     +    ,' deb=  ',debstr(ptstk),' fin=',finstr(ptstk)
       if(debstr(ptstk).le.finstr(ptstk))then
         deb1=debstr(ptstk)
         fin1=finstr(ptstk)
       else
         deb1=1
         if(indir.eq.'*')then
           fin1=mem(mem(stack(ptstk)))
         else
           fin1=mem(stack(ptstk))
         endif
       endif
       buf=' '
       l=len(buf)
       lbuf=0
c       print*,'deb1=',deb1,' fin1=',fin1,' l=',l,' stack=',stack(ptstk)
       do i=deb1,fin1
        if(lbuf.lt.l)then
          lbuf=lbuf+1
          buf(lbuf:lbuf)=char(mem(stack(ptstk)+i))
        endif
       enddo
c       print*,'GETCHN "',buf(1:lbuf),'"'
       end
