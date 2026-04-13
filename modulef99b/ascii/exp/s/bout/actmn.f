      subroutine actmn(nommn)
      character*(*) nommn
c     active le menu de nom nommn
c      en in:
c        nommn : nom du menu a activer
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
     +      'ACTMN: erreur le menu "'                                   #FR
c    +      'ACTMN: error the menu "'                                   #GB
     +      //nomenu(ptmn)(1:lnmenu(ptmn))
     +      //'" n''a jamais ete prepare')                              #FR
c    +      //'" as never been prepared')                               #GB
           return
        endif
        if(nomenu(ptmn)(1:lnmenu(ptmn)).eq.nommn)then
c          call commen(
c     +      'DEBUT ACTMN "'//nomenu(ptmn)(1:lnmenu(ptmn))//'"')
          ptfen=adrfen(ptmn)   ! pointe sur  sa fenetre 
          do j=1,nbbut(ptmn)       ! re active les boutons 
            ptbut=adrbut(listbt(ptmn)+j-1)
            call inqbut(ptbut,typ,cod,lcod,icod,itm,litm,val
     +      ,etaon,etaact,etaaff,rflx)
            etaact=actbut(listbt(ptmn)+j-1)    !bouton re active a son etat initial
c            call strbut(ptbut,itm,litm,val,etaon,etaact,etaaff)  ! force le nouvel etat sans mise a jour de l'ecran 
            call setbut(ptbut,itm,litm,val,etaon,etaact,etaaff)  ! force le nouvel etat avec mise a jour de l'ecran 
          enddo
c         trace la fenetre du menu en gras
          call draw3(0)
          call coltab(colmen(ptmn),.true.,colfnd,coltxt)
          call drwbut(fenmen(1,ptfen),coltxt,epais,epais)   ! affiche le pourtour du menu 
c          call commen(
c     +      'FIN ACTMN "'//nomenu(ptmn)(1:lnmenu(ptmn))//'"')
          return
        endif
      enddo
      cod=nommn
      lcod=len(nommn)
      call wchars('ACTMN: On n''a pas trouve le menu "'                 #FR
c     call wchars('ACTMN: We have not find the menu "'                  #GB
     +    //cod(1:lcod)//'"') 
      call dring
      end
