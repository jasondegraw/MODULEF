      subroutine xgread(etiq,forma,err,end,buf)
      integer etiq
      character*(*) forma
      logical err,end
      character*(*) buf
      include 'td2d.ins'
      include 'genere.ins'
                 
      integer ios

      end=.false.
      err=.false.
      nu_ligne=nu_ligne+1 ! numero ligne lue
      if(etiq.eq.consol)then
        print*,nu_ligne,' ?'
      endif
      read(etiq,forma,err=1,end=2,iostat=ios)buf
c      do l=len(buf),1,-1
c        if(buf(l:l).ne.' ')goto 100
c      enddo
c100   continue
c      print*,'xgread: a lu "',buf(1:max(2,l)),'"  sur',etiq
      return
        
1     continue
      err=.true.
      end=.true.
      print*,'#### xgread erreur ##### IOSTAT=',ios,' etiq=',etiq
      return
        
2     continue
      end=.true.
      end
