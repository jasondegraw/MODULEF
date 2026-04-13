      subroutine dactmn(nommn)
      character*(*) nommn
c     desactive le menu de nom nommn
c      en in:
c        nommn : nom du menu a desactiver
       include 'menus.ins'
c===============================================================
      integer ptmn,j,coltxt,colfnd,ptfen
      integer ptbut,typ,icod,lcod,litm,rflx
      character*256 cod,itm
      logical etaon,etaact,etaaff
      real val


      do ptmn=1,nbmenu
        if(adrfen(ptmn).le.0)then
           call wchars(
     +      'DACTMN: erreur le menu "'                                  #FR
c    +      'DACTMN: error the menu "'                                  #GB
     +      //nomenu(ptmn)(1:lnmenu(ptmn))
     +      //'" n''a jamais ete prepare')                              #FR
c    +      //'" as never been prepared')                               #GB
        endif
        if(nomenu(ptmn)(1:lnmenu(ptmn)).eq.nommn)then
          if(adrmen(adrfen(ptmn)).eq.0)then  ! le menu est eteint
cc           return
          elseif(adrmen(adrfen(ptmn)).ne.ptmn)then  ! le menu n'est pas affiche
            return
          endif
          ptfen=adrfen(ptmn)   ! pointe sur  sa fenetre 
          if(adrmen(adrfen(ptmn)).ne.0)then  ! le menu n'est pas eteint
c           trace la fenetre du menu en mince
            call coltab(colmen(ptmn),.true.,colfnd,coltxt)
            call clip(.false.)
            call drwbut(fenmen(1,ptfen),colfnd,epais,epais)   ! affiche le pourtour du menu 
            call drwbut(fenmen(1,ptfen),coltxt,mince,mince)   ! affiche le pourtour du menu 
          endif
          do j=1,nbbut(ptmn)       ! desactive les boutons 
            ptbut=adrbut(listbt(ptmn)+j-1)
            call inqbut(ptbut,typ,cod,lcod,icod,itm,litm,val
     +      ,etaon,etaact,etaaff,rflx)
            etaact=.false.    !bouton deactive
            call strbut(ptbut,itm,litm,val,etaon,etaact,etaaff)  ! force le nouvel etat sans mise a jour de l'ecran 
c            call setbut(ptbut,itm,litm,val,etaon,etaact,etaaff)  ! force le nouvel etat avec mise a jour de l'ecran
          enddo
          return
        endif
      enddo
      cod=nommn
      lcod=len(nommn)
      call wchars('DACTMN: On n''a pas trouve le menu "'                #FR
c     call wchars('DACTMN: We have not find the menu "'                 #GB
     +    //cod(1:lcod)//'"') 
      call dring
      end
