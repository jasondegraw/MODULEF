      subroutine eteifn(nmfen)
      character*(*) nmfen
c     eteint la fenetre de nom nmfen
c      en in:
c        nmfen : nom du menu a eteindre
       include 'menus.ins'
c===============================================================
      integer j,ptmn,coltxt,colfnd,ptfen
      integer ptbut,typ,icod,lcod,litm,rflx
      character*256 cod,itm
      logical etaon,etaact,etaaff
      real val


      do ptfen=1,nbfen ! recherche la fenetre 
        if(nmfen.eq.nomfen(ptfen)(1:lnfen(ptfen)))then  ! on a trouve la fenetre 
          if(adrmen(ptfen).eq.0)then  ! le menu de la fenetre est deja  eteint
            return
          endif
          ptmn=adrmen(ptfen)   ! pointe sur  le menu a eteindre
          adrmen(ptfen)=0      ! la fenetre n'a plus rien dedans 
          call coltab(colmen(ptmn),.true.,colfnd,coltxt)
          call draw3(0)
          call clip(.false.)
          call debfac(0)
           call drwbut(fenmen(1,ptfen),colfnd,mince,mince)   ! eteint l'interieur du menu 
          call finfac
c          call update
          call drwbut(fenmen(1,ptfen),colfnd,epais,epais)   ! affiche le pourtour du menu 
          do j=1,nbbut(ptmn)    ! desactive les boutons 
            ptbut=adrbut(listbt(ptmn)+j-1)
            call inqbut(ptbut,typ,cod,lcod,icod,itm,litm,val
     +      ,etaon,etaact,etaaff,rflx)
            etaaff=.false.    !bouton non affichable
            call strbut(ptbut,itm,litm,val,etaon,etaact,etaaff)  ! force le nouvel etat sans mise a jour de l'ecran
          enddo
          return
        endif
      enddo
      cod=nmfen
      lcod=len(nmfen)
      call wchars('ETEIFN: On n''a pas trouve la fenetre "'             #FR
c     call wchars('ETEIFN: We do not find the wiewport "'               #GB
     +    //cod(1:lcod)//'"') 
      call dring
      end
