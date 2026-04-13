      subroutine writek(string)
      character*(*) string
 
c     ecrit la chaine string sans retour chariot
 
c      pour APOLLO
       write(*,'(a,$)',err=2)string(1:len(string))
c       pour VAX sous VMS
c       type *,string(1:len(string))
      return
 
2     continue
      print*,'erreur dans writek (4107    ) '
      return
      end
