      subroutine zgread(nuetiq,forma,err,end,buf)
      integer nuetiq
      character*(*) forma
      logical err,end
      character*(*) buf
                 
      integer ios
      end=.false.
      err=.false.
c      print*,'nuetiq=',nuetiq
c      print*,'len=',len(buf)
c      print*,'format "',forma(1:len(forma)),'"'
      read(nuetiq,forma,err=1,end=2,iostat=ios)buf
c      print*,'on a lu "',buf(1:len(buf)),'"'
      return
        
1     continue
      err=.true.
      print*,'#### zgread erreur ##### IOSTAT=',ios,' etiq=',nuetiq
      return
        
2     continue
      end=.true.
      end
