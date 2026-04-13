      subroutine trace(namfil,tracet)
      character*(*) namfil
      integer tracet
      external longg
      integer longg

      integer l,ls,ist,count
      character*256 buf
      character*24 standard
      logical exist

      if(tracet.gt.6)then
        print*,'#### Fermeture du fichier de trace',tracet
        close(tracet)
      endif
      buf=namfil
      l=longg(buf)
      standard='YG_trace'
      ls=longg(standard)
      count=0
1     continue
      if(l.eq.0)then  ! on prend la trace standart
        call getunf(tracet,standard,' ')
        if(tracet.eq.0)then
          print*,'#####TRACE: ERREUR dans open de la Trace Standard'
     +          ,' On prend le tty'
          tracet=6
        else
          print*,'TRACE sur "',standard,'"'
        endif
      elseif(buf(1:l).eq.'tty')then    ! trace sur tty
c       trace sur tty
        tracet=6
        print*,'TRACE sur "tty"'
      else     ! on prend la trace utilisateur
        call getunf(tracet,buf,' ')
        if(tracet.eq.0)then
          print*,'#####TRACE: ERREUR dans open de la Trace Utilisateur.'
     +        ,' On prend la Trace Standard'
          l=0
          goto 1
        endif
        print*,'TRACE sur "',buf(1:l),'"'
      endif
      write(tracet,*)' listing '
      end
