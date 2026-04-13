      subroutine inputt(nmax,n,ibuf)
      integer nmax,n
      common/f3dtx1/buf
      character*(*) ibuf
      character*160 buf
c     version 32 bits
c     lit nmax carac au plus sur si et les range dans ibuf
c     a raison de un carac / octets
c     renvoie dans n le nombre de carac effectivement lu
c     la chaine se termine par rc si plus courte que le max
c
      do 200 i=1,nmax
200   buf(i:i)=' '
      call rdcart(buf)
      do 1 i=nmax,1,-1
       n=i
       if(buf(i:i).ne.' ')goto 2
1     continue
      n=0
2     continue
      n=min(n,nmax)
      do 3 i=n+1,nmax
3      ibuf(i:i)=' '
      if(n.le.0) return
      ibuf(1:n)=buf(1:n)
      end
