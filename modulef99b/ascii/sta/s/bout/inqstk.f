      subroutine inqstk(nmfen,nommn,lnm,n)
      integer n,lnm(n)
      character*(*)nmfen
      character*64 nommn(n)
c     renvoie la pile des nom de menus de la fenetre nmfen
c    in:
c     nmfen = nom de la fenetre
c         n = nombre maxi de noms a renvoyer
c    out:
c     nommn = ensemble des noms des menus empiles sous la fenetre nommn
c      lnm  = ensembles des nombre de caracteres des noms des menus
c       n   = nombre de noms de menus empiles sous la fenetre nommn
       include 'menus.ins'
c===================================================================
      integer ptmn,ptfen,i,nmax,nb

      nmax=n      
      n=0
      do ptfen=1,nbfen ! recherche la fenetre 
        if(nmfen.eq.nomfen(ptfen)(1:lnfen(ptfen)))then  ! on a trouve la fenetre 
          ptmn=stkmen(ptfen)
          nb=0
2         continue
          if(ptmn.gt.0)then
            nb=nb+1
            ptmn=lnkmen(ptmn)
            goto 2
          endif
          ptmn=stkmen(ptfen)
          n=nb+1
1         continue
          if(ptmn.gt.0)then
            n=n-1
            if(n.le.nmax)then
              nommn(n)=nomenu(ptmn)(1:lnmenu(ptmn))
              lnm(n)=lnmenu(ptmn)
            endif
            ptmn=lnkmen(ptmn)
            goto 1
          endif
          n=min(nb,nmax)
          return
        endif
      enddo
      call wchars('INQSTK: On n''a pas trouve la fenetre "',nmfen,'"')  #FR
c     call wchars('INQSTK: We do not find the viewport "',nmfen,'"')    #GB
      call dring
      end
