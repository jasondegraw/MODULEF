      subroutine lirmn(nfic,namfic)
c     lit un fichier asci de description de menus
      integer nfic
      character*(*) namfic
c     en in:
c         nfic = etiquette logique de lecture
c       namfic = nom du fichier
       include 'menus.ins'
       external longg,ptccod
       integer longg,ptccod
c===============================================================
      integer status,l,li,i,j,lnom
      character *64 nombut
      character*255 nomfic,buff
      integer ptbut,typ,icod,lcod,litm,rflx
      character*132 cod,itm
      logical etaon,etaact,etaaff
      real val
      real rvb(3,4)
         
      lnom=longg(namfic)
      nomfic=namfic(1:lnom)//'.menus'
      lnom=lnom+6
      call lirbut(nfic,namfic,0)     ! LECTURE DES BOUTONS
      open(nfic,file=nomfic(1:lnom),form='FORMATTED',status='OLD'
     +        ,iostat=status)
      if(status.ne.0)then
        call wchari(status,
     +       'LIRMN:erreur a l''ouverture de "'                         #FR
c    +       'LIRMN:error while opening file "'                         #GB
     +       //nomfic(1:lnom)//'"')
        call dring
        return
      endif
       
       li=0
       nbmenu=nbmenu+1
       li=li+1
       colmen(nbmenu)=0
       read(nfic,*,end=888,err=999)nomenu(nbmenu),nbbut(nbmenu)
       lnmenu(nbmenu)=longg(nomenu(nbmenu))
       if(verbose)then
         call wchari(nbmenu,'LIRMN: "'//nomfic(1:lnom)//'"')
cccc     +         //nomenu(nbmenu)(1:lnmenu(nbmenu))//'"')
       endif
       listbt(nbmenu)=nnbut+1
c       write(*,*)-1,'              ',nomenu(nbmenu)(1:lnmenu(nbmenu))
       do i=1,nbbut(nbmenu)
         nnbut=nnbut+1
         li=li+1
         read(nfic,*,end=887,err=999)nombut
         l=longg(nombut)
         ptbut=ptccod(nombut(1:l))
         if(ptbut.le.0)then
           call wchars(
     +         'LIRMN: erreur on n''a pas trouve le bouton"'            #FR
c    +         'LIRMN: error we can not find the button"'               #GB
     +           //nombut(1:l)
     +           //'"  dans le fichier "'                               #FR
c    +           //'"  in the file "'                                   #GB
     +           //nomfic(1:lnom)//'"' )
           call dring
           nnbut=nnbut-1
           nbbut(nbmenu)=nbbut(nbmenu)-1
         else
           adrbut(nnbut)=ptbut
           call inqbut(ptbut,typ,cod,lcod,icod,itm,litm,val
     +      ,etaon,etaact,etaaff,rflx)
           actbut(nnbut)=etaact  ! sauve l'etat initial d'activation des boutons 
           etaaff=.false.    !bouton non affichable
           call strbut(ptbut,itm,litm,val,etaon,etaact,etaaff)
c           if(icod.gt.0)write(*,*)icod
c     +                  ,'       Sorry pas de help pour ce bouton'
         endif
       enddo
c      rvb du menu
       read(nfic,*,end=888,err=999)((rvb(i,j),i=1,3),j=3,4)
       do j=1,2
         do i=1,3
            rvb(i,j)=rvb(i,j+2)
         enddo
       enddo
       call addrvb(rvb,colmen(nbmenu))
       goto 888

887   continue ! end of file dans les boutons ?
      write(buff,'(a,i5)')
     +       'LIRMN: END OF FILE in "'//nomfic(1:lnom)//'" at line:',li
      call wchars(buff)
      call dring
      nnbut=nnbut-1
      nbbut(nbmenu)=nbbut(nbmenu)-1
      close(nfic)
      return

999   continue ! erreure de lecture
      write(buff,'(a,i5)') 
     +   'LIRMN: erreur de lecture dans "'                              #FR
c    +   'LIRMN: error while reading file "'                            #GB
     +   //nomfic(1:lnom)
     +   //'" a la ligne:'                                              #FR
c    +   //'" at line number:'                                          #GB
     +   ,li
      call wchars(buff)
      call dring

888   continue ! end of file
      close(nfic)
      end   
