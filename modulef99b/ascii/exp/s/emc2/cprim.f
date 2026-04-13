      subroutine cprim(buf,l)
      character*(*) buf
      integer l
c
c     comprime les blancs et les zeros de trop
c
      integer i
 
1     continue
      i=index(buf,'.000000 ')
      if(i.ne.0)then
        buf(i+1:i+6)=' '
        goto 1
      endif
      i=index(buf,'.00000 ')
      if(i.ne.0)then
        buf(i+1:i+5)=' '
        goto 1
      endif
      i=index(buf,'.0000 ')
      if(i.ne.0)then
        buf(i+1:i+4)=' '
        goto 1
      endif
      i=index(buf,'.000 ')
      if(i.ne.0)then
        buf(i+1:i+3)=' '
        goto 1
      endif
      i=index(buf,'.00 ')
      if(i.ne.0)then
        buf(i+1:i+2)=' '
        goto 1
      endif
      i=index(buf,'.0 ')
      if(i.ne.0)then
        buf(i+1:i+1)=' '
        goto 1
      endif
      i=index(buf,'00000E')
      if(i.ne.0)then
        buf(i:i+4)=' '
        goto 1
      endif
      i=index(buf,'0000E')
      if(i.ne.0)then
        buf(i:i+3)=' '
        goto 1
      endif
      i=index(buf,'000E')
      if(i.ne.0)then
        buf(i:i+2)=' '
        goto 1
      endif
      i=index(buf,'00E')
      if(i.ne.0)then
        buf(i:i+1)=' '
        goto 1
      endif
      i=index(buf,'0E')
      if(i.ne.0)then
        buf(i:i)=' '
        goto 1
      endif
      i=index(buf,'E+00')
      if(i.ne.0)then
        buf(i+1:i+4)=' '
        goto 1
      endif
      l=1
      do 2 i=1,len(buf)
        if(buf(i:i).ne.' ')then
          buf(l:l)=buf(i:i)
          l=l+1
        endif
2     continue
      l=l-1
      buf(l+1:len(buf))=' '
      return
      end
