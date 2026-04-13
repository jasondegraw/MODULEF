      subroutine eteimn(nommn)
      character*(*) nommn
c     eteint le menu de nom nommn
c      en in:
c        nommn : nom du menu a eteindre
       include 'menus.ins'
c===============================================================
      integer ptmn,j,coltxt,colfnd,ptfen
      integer ptbut,typ,icod,lcod,litm,rflx
      character*132 cod,itm
      logical etaon,etaact,etaaff
      real val


      do ptmn=1,nbmenu
        if(adrfen(ptmn).le.0)then
           print*,'ETEIMN: erreur le menu "'
     +      ,nomenu(ptmn)(1:lnmenu(ptmn)),'" n''a jamais ete prepare'
        endif
        if(nomenu(ptmn)(1:lnmenu(ptmn)).eq.nommn)then
          if(adrmen(adrfen(ptmn)).eq.0)then  ! le menu est deja  eteint
           return
          elseif(adrmen(adrfen(ptmn)).ne.ptmn)then  ! le menu n'est pas affiche
            return
          endif
c          call commen(
c     +      'DEBUT ETEIMN "'//nomenu(ptmn)(1:lnmenu(ptmn))//'"')
          ptfen=adrfen(ptmn)   ! pointe sur  sa fenetre 
          adrmen(ptfen)=0      ! la fenetre n'a plus rien dedans 
          call coltab(colmen(ptmn),.true.,colfnd,coltxt)
          call clip(.false.)
          call debfac(0)
           call drwbut(fenmen(1,ptfen),colfnd,mince,mince)   ! affiche le fond du menu 
          call finfac
c          call update
          call drwbut(fenmen(1,ptfen),colfnd,epais,epais)   ! affiche le pourtour du menu 
          do j=1,nbbut(ptmn)       ! desactive les boutons 
            ptbut=adrbut(listbt(ptmn)+j-1)
            call inqbut(ptbut,typ,cod,lcod,icod,itm,litm,val
     +      ,etaon,etaact,etaaff,rflx)
            etaaff=.false.    !bouton non affichable
            call strbut(ptbut,itm,litm,val,etaon,etaact,etaaff)
          enddo
c          call commen(
c     +        'FIN ETEIMN "'//nomenu(ptmn)(1:lnmenu(ptmn))//'"')
          return
        endif
      enddo
      print*,'ETEIMN: On n''a pas trouve le menu "',nommn,'"'
      call dring
      end
