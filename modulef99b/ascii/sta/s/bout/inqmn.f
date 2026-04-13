      subroutine inqmn(nmfen,nommn,lnm)
      character*(*) nommn,nmfen
      integer lnm
c     renvoie le nom du menu affiche dans la fenetre nmfen
c      en in:
c        nmfen = nom de la fenetre
c      en out:
c        nommn = nom du menu affiche dans la fenetre nmfen
c         lnm  = nombre de caracteres  de nommn
       include 'menus.ins'
c===============================================================
      integer ptmn,ptfen
      
      lnm=0
      do ptfen=1,nbfen ! recherche la fenetre 
        if(nmfen.eq.nomfen(ptfen)(1:lnfen(ptfen)))then  ! on a trouve la fenetre 
          if(adrmen(ptfen).eq.0)then  ! le menu de la fenetre est eteint
            return
          endif
          ptmn=adrmen(ptfen)   ! pointe sur  le menu
          nommn=nomenu(ptmn)
          lnm=lnmenu(ptmn)      
          return
        endif
      enddo
      call wchars('INQMN: On n''a pas trouve la fenetre "',nmfen,'"')   #FR
c     call wchars('INQMN: We do not find the viewport "',nmfen,'"')     #GB
      call dring
      end
