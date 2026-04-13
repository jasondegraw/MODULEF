      subroutine pushmn(nommn)
      character*(*) nommn
c     empile le menu nommn et l'affiche
       include 'menus.ins'
c===================================================================
      integer ptmn,ptfen,nb
      character*255 buf
      
      do ptmn=1,nbmenu
        if(adrfen(ptmn).le.0)then
           call wchars(
     +      'PUSHMN: erreur le menu "'                                  #FR
c    +      'PUSHMN: error the menu "'                                  #GB
     +      //nomenu(ptmn)(1:lnmenu(ptmn))
     +      //'" n''a jamais ete prepare')                              #FR
c    +      //'" as never been prepared')                               #GB
           call dring
           return
        endif
        if(nomenu(ptmn)(1:lnmenu(ptmn)).eq.nommn)then
          ptfen =adrfen(ptmn)   ! pointe sur  sa fenetre 
          if(lnkmen(ptmn).ne.0.or.ptmn.eq.stkmen(ptfen))then
            buf=nommn
            nb=len(nommn)
            call wchars(
     +        'PUSHMN: Erreur le menu "'                                #FR
c    +        'PUSHMN: Error the menu "'                                #GB
     +        //buf(1:nb)
     +        //'" est deja empiler!')                                  #FR
c    +        //'" is still in stack!')                                 #GB
            call dring
            return
          endif
          lnkmen(ptmn)=stkmen(ptfen)  ! on chaine en tete 
          if(stkmen(ptfen).gt.0)then
c            call dactmn(nomenu(stkmen(ptfen))(1:lnmenu(stkmen(ptfen)))) ! desactive le menu de la fenetre 
            call eteimn(nomenu(stkmen(ptfen))(1:lnmenu(stkmen(ptfen)))) ! etein le menu de la fenetre 
          endif
          stkmen(ptfen)=ptmn
          call actmn(nomenu(ptmn)(1:lnmenu(ptmn))) ! active le sommet de pile 
          call affmn(nomenu(ptmn)(1:lnmenu(ptmn)))
          return
        endif
      enddo
      buf=nommn
      nb=len(nommn)
      call wchars(
     +     'PUSHMN: On n''a pas trouve le menu "'                       #FR
c    +     'PUSHMN: We do not find the menu "'                          #GB
     +     //buf(1:nb)//'"')
      call dring
      end
