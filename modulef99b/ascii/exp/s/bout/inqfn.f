      subroutine inqfn(nommn,nmfen,lnmfen)
      character*(*) nommn,nmfen
      integer lnmfen
c     renvoie le nom de la fenetre dans la quelle se trouve le menu  nommn
c      en in:
c        nommn = nom du menu 
c      en out:
c        nmfen = nom de la fenetre dans la quelle il est
c       lnmfen = nombre de caracteres  de nmfen
       include 'menus.ins'
c===============================================================
      integer ptmn,ptfen

      do ptmn=1,nbmenu
        if(adrfen(ptmn).le.0)then
           call wchars(
     +          'INQFN: erreur le menu "'                               #FR
c    +          'INQFN: error the menu "'                               #GB
     +          //nomenu(ptmn)(1:lnmenu(ptmn))
     +          //'" n''a jamais ete prepare')                          #FR
c    +          //'" has never been prepared')                          #GB
           lnmfen=0
           return
        endif
        if(nomenu(ptmn)(1:lnmenu(ptmn)).eq.nommn)then
          ptfen =adrfen(ptmn)   ! pointe sur  sa fenetre 
          nmfen =nomfen(ptfen)
          lnmfen=lnfen(ptfen)
          return
        endif
      enddo
      lnmfen=0
      call wchars('INQFN: On n''a pas trouve le menu "',nommn,'"')      #FR
c     call wchars('INQFN: We do not find the menu "',nommn,'"')         #GB
      end
