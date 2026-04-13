      subroutine popfn(nmfen,n)
      character*(*)nmfen
      integer n
c     desempile de n la fenetre nmfen et affiche le sommet de pile
c     si n=0 on desempile tout
       include 'menus.ins'
c===================================================================
      integer ptmn,ptfen,i,nb,j
      character*255 buf
      
      do ptfen=1,nbfen ! recherche la fenetre 
        if(nmfen.eq.nomfen(ptfen)(1:lnfen(ptfen)))then  ! on a trouve la fenetre 
          if(stkmen(ptfen).gt.0)then
            ptmn=stkmen(ptfen)
            if(n.gt.0)then
              nb=n
            else
              nb=1000
            endif
            do i=1,nb
              if(ptmn.gt.0)then
                call eteimn(nomenu(ptmn)(1:lnmenu(ptmn))) ! etein le menu de la fenetre 
                j=lnkmen(ptmn)  ! suivant 
                lnkmen(ptmn)=0 ! met le pointeur lnkmen a vide 
                ptmn=j          ! on pointe sur le suivant 
              else
c                print*,'POPFN: pile de la fenetre "',nmfen,'" vide!!'
                stkmen(ptfen)=ptmn
                return
              endif
            enddo
            stkmen(ptfen)=ptmn
            if(ptmn.gt.0)then
              call actmn(nomenu(ptmn)(1:lnmenu(ptmn))) ! active le sommet de pile 
              call affmn(nomenu(ptmn)(1:lnmenu(ptmn)))
            endif
c          else  ! pile deja vide 
c            print*,'POPFN: pile de la fenetre "',nmfen,'" deja vide??'
          endif
          return
        endif
      enddo
      buf=nmfen
      nb=len(nmfen)
      call wchars(
     +       'POPFN: On n''a pas trouve la fenetre "'                   #FR
c    +       'POPFN: we can not find the viewport "'                    #GB
     +       //buf(1:nb)//'"')  
      call dring
      end
