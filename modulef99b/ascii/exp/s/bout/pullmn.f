      subroutine pullmn(nommn)
      character*(*) nommn
c     remplace le sommet de pile par le menu nommn et l'affiche
       include 'menus.ins'
c===================================================================
      integer ptmn,ptfen,j
      character*255 buff
      
      do ptmn=1,nbmenu
        if(adrfen(ptmn).le.0)then
           call wchars(
     +       'PULLMN: erreur le menu "'                                 #FR
c    +       'PULLMN: error the menu "'                                 #GB
     +      //nomenu(ptmn)(1:lnmenu(ptmn))
     +      //'" n''a jamais ete prepare')                              #FR
c    +      //'" as never been prepared')                               #GB
           call dring
           return
        endif
        if(nomenu(ptmn)(1:lnmenu(ptmn)).eq.nommn)then
          ptfen =adrfen(ptmn)   ! pointe sur  sa fenetre 
          if(stkmen(ptfen).gt.0)then
            call eteimn(nomenu(stkmen(ptfen))(1:lnmenu(stkmen(ptfen)))) ! etein le menu de la fenetre 
c            call dactmn(nomenu(stkmen(ptfen))(1:lnmenu(stkmen(ptfen)))) ! desactive le menu de la fenetre 
            j=lnkmen(stkmen(ptfen)) ! suivant du sommet 
            lnkmen(stkmen(ptfen))=0 ! met a vide stkmen du sommet
            lnkmen(ptmn)=j
            stkmen(ptfen)=ptmn
            call actmn(nomenu(ptmn)(1:lnmenu(ptmn))) ! active le sommet de pile 
            call affmn(nomenu(ptmn)(1:lnmenu(ptmn)))
          else
            lnkmen(ptmn)=0
            call wchars('PULLMN: Pile vide...?')                        #FR
c           call wchars('PULLMN: Empty stack...?')                      #GB
          endif
          return
        endif
      enddo
      buff=nommn
      j=len(nommn)
      call wchars(
     +      'PULLMN: On n''a pas trouve le menu "'                      #FR
c    +      'PULLMN: We do not find the menu "'                         #GB
     +       //buff(1:j)//'"')
      call dring
      end
