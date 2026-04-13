      subroutine inqamn(nb,noms,lnoms)
      integer nb
      character*64 noms(nb)
      integer      lnoms(nb)
c     renvoie l'ensemble des menus actifs
c   en in :
c      nb = taille maxi des tableaux de recuperations ( noms,lnoms)
c   en out:
c     nb = nombre de menus actifs
c    noms = ensemble des noms des menus actifs
c   lnoms = nombre de caracteres des noms
       include 'menus.ins'
       external longg,ptccod
       integer longg,ptccod
c===============================================================
      integer ptfen,ptmn,maxm

      maxm=nb
      nb=0
      do ptfen=1,nbfen ! recherche la fenetre 
        if(adrmen(ptfen).gt.0)then  ! le menu de la fenetre est actif
          ptmn=adrmen(ptfen)   ! pointe sur  le menu a eteindre
          nb=nb+1
          if(nb.gt.maxm)then
            nb=maxm
            return
          else
            noms(nb)=nomenu(ptfen)
            lnoms(nb)=lnmenu(ptfen)
          endif
        endif
      enddo
      end
