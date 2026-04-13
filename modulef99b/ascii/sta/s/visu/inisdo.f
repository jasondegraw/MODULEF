      subroutine inisdo
c     cree la liste des sous domaines
      include 'td2d.ins'
      external pticod
      integer pticod
c ======================================================================
      integer j,k,lbuf
      integer n,tab(maxref)
      character*256 buf
      integer szbuf   !  nombre de caracteres de buf
      parameter(szbuf=256)
          
      buf='SousDoms: '
      lbuf=10
      n=0
      call xtrefe(tab,n)
c      print*,' inisdo: tab=',(tab(k),k=1,min(n,maxref))
      if(n.lt.1)then
        buf(lbuf:)=' Pas de numero de sous dom ?'
        lbuf=lbuf+28
      else
        write(buf(lbuf:),'(i3)')tab(1)
        lbuf=lbuf+3
        do k=2,min(n,maxref,(szbuf-13-1)/4)
          write(buf(lbuf:),'(a,i3)') ',' , tab(k)
          lbuf=min(lbuf+4,szbuf)
        enddo
c       suprime les blancs inutiles
        k=0
        do j=10,lbuf
          if(k.ne.0)buf(j-k:j-k)=buf(j:j)
          if(buf(j:j).eq.' ')then
            k=k+1
          endif
        enddo
        lbuf=lbuf-k
      endif 
      if(n.gt.maxref)then
        call setitm(pticod(sousdoms),buf(1:lbuf)//'; ...')
      else
        call setitm(pticod(sousdoms),buf(1:lbuf)//';')
      endif
      end
