      subroutine affmn(nommn)
      character*(*) nommn
c     affiche le menu de nom nommn et rend affichable ses boutons
c      en in:
c        nommn : nom du menu a afficher
       include 'menus.ins'
c===============================================================
      integer ptmn,j,ptmn1,ptfen
      integer ptbut,typ,icod,lcod,litm,rflx,coltxt,colfnd
      character*132 cod,itm
      logical etaon,etaact,etaaff,draw
      real val


      do ptmn=1,nbmenu
        if(adrfen(ptmn).le.0)then
           call wchars(
     +          'AFFMN: erreur le menu "'                               #FR
c    +          'AFFMN: error the menu "'                               #GB
     +          //nomenu(ptmn)(1:lnmenu(ptmn))
     +          //'" n''a jamais ete prepare')                          #FR
c    +          //'" has never been prepared')                          #GB
        endif
        if(nomenu(ptmn)(1:lnmenu(ptmn)).eq.nommn)then
c          call commen('DEB AFFMN "'//nomenu(ptmn)(1:lnmenu(ptmn))//'"')
          if(adrmen(adrfen(ptmn)).eq.ptmn)then
c             print*,'le menu est deja affiche dans sa fenetre'
          elseif(adrmen(adrfen(ptmn)).gt.0)then  ! il y avait un menu d'affiche dans cette fenetre 
            ptmn1=adrmen(adrfen(ptmn))
            call eteimn( nomenu(ptmn1)(1:lnmenu(ptmn1)) ) ! on eteint le menu qui etait affiche 
          endif
          ptfen=adrfen(ptmn)    ! pointe sur sa fenetre 
          adrmen(ptfen)=ptmn    ! la fenetre a le menu ptmn d'affiche 
          call coltab(colmen(ptmn),.true.,colfnd,coltxt)
          draw=.false.
          call clip(.false.)
          call draw3(0)
          call debfac(0)
            call drwbut(fenmen(1,ptfen),colfnd,mince,mince)   ! affiche le fond du menu 
          call finfac
c          call update
c         trace la fenetre du menu en gras
          call drwbut(fenmen(1,ptfen),coltxt,epais,epais)   ! affiche le pourtour du menu 
          do j=1,nbbut(ptmn)     ! affiche les boutons du menu 
            ptbut=adrbut(listbt(ptmn)+j-1)
            call inqbut(ptbut,typ,cod,lcod,icod,itm,litm,val
     +      ,etaon,etaact,etaaff,rflx)
            if(typ.eq.tecran.or.typ.eq.outxt)then    ! affiche d'abord les ecran et les outxt
              draw=etaaff
              etaaff=.true.    !rend  les bouton affichable
              call setbut(ptbut,itm,litm,val,etaon,etaact,etaaff) ! force le nouvel etat avec mise a jour de l'ecran 
              if(draw)call butaff(ptbut)
            endif
          enddo
          do j=1,nbbut(ptmn)     ! affiche les boutons du menu 
            ptbut=adrbut(listbt(ptmn)+j-1)
            call inqbut(ptbut,typ,cod,lcod,icod,itm,litm,val
     +      ,etaon,etaact,etaaff,rflx)
            if(typ.ne.tecran.and.typ.ne.outxt)then    ! affiche les autres
              draw=etaaff
              etaaff=.true.    !rend  les bouton affichable
              call setbut(ptbut,itm,litm,val,etaon,etaact,etaaff) ! force le nouvel etat avec mise a jour de l'ecran 
              if(draw)call butaff(ptbut)
            endif
          enddo
c          call commen('FIN AFFMN "'//nomenu(ptmn)(1:lnmenu(ptmn))//'"')
          return
        endif
      enddo
      call wchars('AFFMN: On n''a pas trouve le menu "',nommn,'"')      #FR
c     call wchars('AFFMN: We do not find the menu "',nommn,'"')         #GB
c      do ptmn=1,nbmenu
c        print*,'AFFMN:',ptmn,' "',nomenu(ptmn)(1:lnmenu(ptmn)),'"'
c      enddo
      call dring
      end
