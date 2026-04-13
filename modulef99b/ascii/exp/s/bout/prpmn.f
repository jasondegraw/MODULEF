      integer function prpmn(nommn,nmfen)
      character*(*) nommn,nmfen
c     prepar le menu de nom nommn et associe ce menu a une fenetre
c      en in:
c       nommn = nom du menu a etre preparer
c       nmfen = nom de la fenetre
c      en out:
c        prpmn = 0 si tout est ok
c              = 1 si on n'a pas trouve le menu
c              = 2 si on n'a pas trouve la fenetre
       include 'menus.ins'
c===============================================================
      integer ptmn,i,j,ptbut
      real minsiz,siz
      integer typ,icod,lcod,litm,rflx
      character*255 cod,itm
      logical etaon,etaact,etaaff
      real val

      do ptmn=1,nbmenu   ! recherche du menu: il doit exister
        if(nomenu(ptmn)(1:lnmenu(ptmn)).eq.nommn)then
          do j=1,nbfen ! recherche la fenetre 
            if(nmfen.eq.nomfen(j)(1:lnfen(j)))then
              adrfen(ptmn)=j  !le menu pointe sur cette fenetre 
              minsiz=0.6
              do i=1,nbbut(ptmn) ! preparation des boutons 
                ptbut=adrbut(listbt(ptmn)+i-1)
                call prpbut(fenmen(1,adrfen(ptmn)),ptbut)
                prpmn=0
                call inqbut(ptbut,typ,cod,lcod,icod,itm,litm,val
     +         ,etaon,etaact,etaaff,rflx)
                if(typ.eq.but)then
                  call inqszt(ptbut,siz)
                  minsiz=min(minsiz,siz)
                endif
              enddo
              do i=1,nbbut(ptmn) ! on affect la plus petite taille aux boutons 
                ptbut=adrbut(listbt(ptmn)+i-1)
                call inqbut(ptbut,typ,cod,lcod,icod,itm,litm,val
     +         ,etaon,etaact,etaaff,rflx)
                if(typ.eq.but)then
                  call setszt(ptbut,minsiz)
                endif
              enddo
              return
            endif
          enddo
          cod=nmfen
          lcod=len(nmfen)
          call wchars(
     +       'PRPMN: On n''a pas trouve la fenetre "'                   #FR
c    +       'PRPMN: we can not find the viewport "'                    #GB
     +          //cod(1:lcod)//'"') 
          call dring
          prpmn=2
          return
        endif
      enddo
      cod=nommn
      lcod=len(nommn)
      call wchars(
     +       'PRPMN: On n''a pas trouve le menu "'                      #FR
c    +       'PRPMN: we can not find the menu "'                        #GB
     +          //cod(1:lcod)//'"') 
      call dring
      prpmn=1
      do ptmn=1,nbmenu
        print*,'PRPMN:',ptmn,' "',nomenu(ptmn)(1:lnmenu(ptmn)),'"'
      enddo
      end
