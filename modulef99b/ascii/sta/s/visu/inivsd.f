      subroutine inivsd
c      init liste des sous domaines a voir
       include 'td2d.ins'
       external pticod
       integer pticod
c ======================================================================
       integer i,j,k,lbuf
       character*256 buf
        
       lbuf=1
       buf=' '
       do i=1,maxref
         if(filtref(i,fmark).eq.fin)then
           goto 1
         elseif(filtref(i,fmark).eq.tous)then
           buf=' TOUS'
           lbuf=5
           goto 1
         else
           if(i.eq.1)then
             write(buf(lbuf:),'(i5)') filtref(i,fmark)
             lbuf=lbuf+5
           else
             write(buf(lbuf:),'(a,i5)') ',' , filtref(i,fmark)
             lbuf=min(lbuf+5+1,255)
           endif
c          suprime les blancs inutiles
           k=0
           do j=1,lbuf
             buf(j-k:j-k)=buf(j:j)
             if(buf(j:j).eq.' ')then
               k=k+1
             endif
           enddo
           lbuf=lbuf-k
           if(k.ne.0)lbuf=lbuf+1
         endif
       enddo
1      continue
       if(lbuf.eq.1)then
         filtref(1,fmark)=tous
         filtref(2,fmark)=fin
         buf=' TOUS'
         lbuf=5
       endif
       call inintx(pticod(voirsousdoms),buf(1:lbuf)//';')
       end
