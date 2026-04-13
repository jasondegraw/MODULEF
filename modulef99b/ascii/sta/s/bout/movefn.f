      subroutine movefn(nmfen,ff)
      real ff(4)
      character*(*)nmfen
c     bouge la position de la fenetre nmfen 
c        ff est sa nouvelle position
       include 'menus.ins'
      external prpmn
      integer prpmn
c===================================================================
      integer ptmn,ptfen,i,nb,ii
      character*256 buf
      
      do ptfen=1,nbfen ! recherche la fenetre 
        if(nmfen.eq.nomfen(ptfen)(1:lnfen(ptfen)))then  ! on a trouve la fenetre 
c         on efface l'ancienne fenetre
          call ligh3(-1,-1,0)
          call debfac(0)
          call rect(fenmen(1,ptfen),fenmen(3,ptfen)
     +             ,fenmen(2,ptfen),fenmen(4,ptfen))
          call finfac
c          call update
          call fenmn(nmfen,ff)  ! redefini la fenetre
          ptmn=stkmen(ptfen)
          i=0
1         continue
          if(ptmn.gt.0)then
            i=i+1
            ii= prpmn(nomenu(ptmn)(1:lnmenu(ptmn)),nmfen) ! re prepare le menu de la fenetre 
            if(i.eq.1)then ! affiche le sommet de pile 
              call affmn(nomenu(ptmn)(1:lnmenu(ptmn))) 
            endif
            ptmn=lnkmen(ptmn)
            goto 1
          endif
          return
        endif
      enddo
      buf=nmfen
      nb=len(nmfen)
      call wchars(
     +       'MOVEFN: On n''a pas trouve la fenetre "'                  #FR
c    +       'MOVEFN: we can not find the viewport "'                   #GB
     +        //buf(1:nb)//'"')
      call dring
      end
