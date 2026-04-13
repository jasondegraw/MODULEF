      subroutine pack(buf,kbuf,n)
      integer buf(n),jbuf(64),kbuf(n)
      character*256 ibuf
      equivalence (jbuf,ibuf)
      if(n.ge.257) then
       print *,' erreur pack plus de 256 caracteres stop'
       call tilt
       stop
      end if
      do 1 i=1,n
       ibuf(i:i)=char(buf(i))
1     continue
      do 2 i=1,(n+3)/4
2      kbuf(i)=jbuf(i)
      end
