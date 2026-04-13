      subroutine inqfmn(nmfen,nommn,lnm,n)
      integer n,lnm(n)
      character*(*)nmfen
      character*64 nommn(n)
c     renvoie l'ensemble des menus associes a la fenetre nommn
c    in:
c     nmfen = nom de la fenetre
c         n = nombre maxi de noms a renvoyer
c    out:
c     nommn = ensemble des noms des menus associes a la fenetre nommn
c      lnm  = ensembles des nombre de caracteres des noms des menus
c       n   = nombre de noms de menus associes a la fenetre nommn
       include 'menus.ins'
c===================================================================
      integer nmax,ptmn

      nmax=n
      n=0
      do ptmn=1,nbmenu
        if(adrfen(ptmn).le.0)then
           call wchars(
     +          'INQFMN: erreur le menu "'                              #FR
c    +          'INQFMN: error the menu "'                              #GB
     +          //nomenu(ptmn)(1:lnmenu(ptmn))
     +          //'" n''a jamais ete prepare')                          #FR
c    +          //'" has never been prepared')                          #GB
        elseif(n.lt.nmax)then
          if(nomfen(adrfen(ptmn))(1:lnfen(adrfen(ptmn))).eq.nmfen)then
            n=n+1
            if(n.gt.nmax)then
              n=nmax
              return
            else
              nommn(n)=nomenu(ptmn)(1:lnmenu(ptmn))
              lnm(n)=lnmenu(ptmn)
            endif
          endif
        else
          return
        endif
      enddo
      end
