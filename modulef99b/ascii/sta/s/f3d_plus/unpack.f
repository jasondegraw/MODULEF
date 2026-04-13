c---------------------------------------------------------------
      subroutine unpack (kbuf,ibuf,n)
      integer ibuf(n),kbuf(n),jbuf(64)
      character*256 buf
      equivalence (jbuf,buf)
      if(n.ge.257) then
       print *,' erreur unpack plus de 256 caracteres stop'
       call tilt
       stop
      end if
      do 2 i=1,(n+3)/4
2      jbuf(i)=kbuf(i)
      do 1 i=1,n
1     ibuf(i)=ichar(buf(i:i))
      return
      end
