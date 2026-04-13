      subroutine lirbut(nfic,namfic,mode)
c     lit un fichier asci de description de boutons
c     mode = mode d'interpretation des data
c       mode = 0 interpretation normale
c       mode = 1  on met les boutons en colone
      integer nfic,mode
      character*(*) namfic
c     en in:
c       nfic = etiquette logique de lecture
c       namfic = nom du fichier
c       mode = mode  d'interpretation des data
c            = 0 interpretation normale
c            = 1  on met les boutons en colone
       include 'external_boutons.ins'
       include 'boutons.ins'
c ======================================================================
      integer i,j,k,status,nbitm,lnom,nbl,nbbmx,nbb,nbrvb,ii
      character*16 buf
      character*255 nomfic,buff
      real dy,hy
     
      nbitm=0 
         
      lnom=longg(namfic)
      nomfic=namfic(1:lnom)//'.boutons'       
cccccccc     nomfic=namfic(1:lnom)//'.boutons'//'_GB'
      lnom=longg(nomfic)
      open(nfic,file=nomfic(1:lnom),form='FORMATTED',status='OLD'
     +        ,iostat=status)
      if(status.ne.0)then
c        call wchari(status,
              print*,
     +        'LIRBUT:erreur a l''ouverture de "'                       #FR
c    +        'LIRBUT:error while opening file "'                       #GB
     +        //nomfic(1:longg(nomfic))//'"'
        call dring
        return
      endif
      nbl=1   ! nombre de lignes lues 
c     nombre de boutons
      read(nfic,*,end=888,err=999)nbbmx
      do nbb=1,nbbmx
       nbbut=nbbut+1
       nbl=nbl+1
       read(nfic,*,end=888,err=999)buf
     +      ,item(nbbut),code(nbbut),icode(nbbut)
     +      ,(xynorm(i,nbbut),i=1,4),butcol(nbbut),reflx(nbbut)
     +      ,onoff(nbbut),affic(nbbut),desbut(nbbut),appear(nbbut)
       butcol(nbbut)=butcol(nbbut)+nbcoul     ! decalage des indices des couleurs 
       litem(nbbut)=longg(item(nbbut))
       lcode(nbbut)=longg(code(nbbut))
c       print*,'nbbut=',nbbut,' "',namfic(1:longg(namfic)),'" '
c     +       ,' code= "',code(nbbut)(1:lcode(nbbut)),'"'
       pttxt(nbbut)=-1     ! adresse de la memoire de texte 
       bastxt(nbbut)=-1    ! bas du texte 
       pretxt(nbbut)=-1    ! 1ere ligne vue 
       shift(nbbut)=0
       peditl(nbbut)=-1   ! ligne editable (intxt) 
       angles(1,nbbut)=0.
       angles(2,nbbut)=pi/2.
       minmax(1,nbbut)=0.
       minmax(2,nbbut)=1.
       valgra(nbbut)=0.5
       nbgrad(nbbut)=5
       if(buf.eq.'bout')then
         typbut(nbbut)=but
         nbitm=nbitm+1
       elseif(buf.eq.'cadr')then
         typbut(nbbut)=cadr
         nbline(nbbut)=1
         siztxt(nbbut)=0.5
       elseif(buf.eq.'comm')then
         typbut(nbbut)=comment
       elseif(buf.eq.'ecran')then
         typbut(nbbut)=tecran
         nbline(nbbut)=1
         siztxt(nbbut)=0.5
       elseif(buf.eq.'intxt')then
         nbl=nbl+1
         read(nfic,*,end=888,err=999)memtxt(nbbut),siztxt(nbbut)
         typbut(nbbut)=intxt
         onoff(nbbut)=.false.    ! intxt en off   
         nbline(nbbut)=1  
         nligtx=nligtx+1
         pttxt(nbbut)=nligtx     ! adresse de la memoire de texte 
         bastxt(nbbut)=nligtx    ! bas du texte 
         pretxt(nbbut)=nligtx    ! 1ere ligne vue 
         nligtx=nligtx+memtxt(nbbut)-1 ! pres pour le coup suivant
         nligtx=nligtx+1
         peditl(nbbut)=nligtx          ! pres pour le coup suivant
         lligtx(peditl(nbbut))=0
       elseif(buf.eq.'outxt')then
         nbl=nbl+1
         read(nfic,*,end=888,err=999)memtxt(nbbut),siztxt(nbbut)
         typbut(nbbut)=outxt
         nligtx=nligtx+1
         pttxt(nbbut)=nligtx     ! adresse de la memoire de texte 
         bastxt(nbbut)=nligtx    ! bas du texte 
         pretxt(nbbut)=nligtx    ! 1ere ligne vue 
         nligtx=nligtx+memtxt(nbbut)-1 ! pres pour le coup suivant
       elseif(buf.eq.'curs')then
         nbl=nbl+1
         if(appear(nbbut).le.2.or.appear(nbbut).eq.5)then
           read(nfic,*,end=888,err=999)nbgrad(nbbut)
     +             ,minmax(1,nbbut),minmax(2,nbbut),valgra(nbbut)
         elseif(appear(nbbut).le.4)then
           read(nfic,*,end=888,err=999)nbgrad(nbbut)
     +             ,minmax(1,nbbut),minmax(2,nbbut),valgra(nbbut)
     +             ,angles(1,nbbut),angles(2,nbbut)
         endif
         typbut(nbbut)=curs
         nbline(nbbut)=1
         valgra(nbbut)=min(max(valgra(nbbut),minmax(1,nbbut))
     +                                      ,minmax(2,nbbut)) 
         nbitm=nbitm+1
         nligtx=nligtx+1
         peditl(nbbut)=nligtx          ! pres pour le coup suivant
         lligtx(peditl(nbbut))=0
       else
         call wchari(nbbut,
     +       'LIRBUT:type inconnu "'//buf(1:4)//'" pour ce bouton')     #FR
c    +       'LIRBUT:unknown type "'//buf(1:4)//'" for that button')    #GB
         call dring
         nbbut=nbbut-1
       endif   
       siztxt(nbbut)=max(siztxt(nbbut),0.1)
      enddo

c     lecture des rvb
      read(nfic,*,end=888,err=999)nbrvb
      do ii=1,nbrvb
       nbcoul=nbcoul+1
       nbl=nbl+1
       read(nfic,*,end=888,err=999)((rvb(i,j,nbcoul),i=1,3),j=1,4)
       do j=1,4   ! mise a jour de tcbut)
         call setcol(rvb(1,j,nbcoul),rvb(2,j,nbcoul),rvb(3,j,nbcoul))
         call inqnco(tcbut(j,nbcoul))
       enddo
      enddo
      goto 888

999   continue ! erreure de lecture
      write(buff,'(a,i5)')
     +      ' lirbut: erreur de lecture dans "'                         #FR
c    +      ' lirbut: error during reading in file "'                   #GB
     +      //nomfic(1:longg(nomfic))
     +      //'" a la ligne:'                                           #FR
c    +      //'" at line:'                                              #GB
     +      ,nbl
      call wchars(buff)
      call wchars('"'//buf//'"')
      call dring

888   continue ! end of file
      close(nfic)
c      nbbut=nbbut-1
      nbligt=nligtx+1         ! nombre  de lignes utilisees 

      if(mode.eq.1.and.nbitm.ne.0)then
        k=0
        dy=1./nbitm 
        hy=1./(nbitm+1)
        do i=nbbut,1,-1
          if(    typbut(i).eq.but
     +       .or.typbut(i).eq.curs
     +    )then
             xynorm(1,i)=0.05
             xynorm(2,i)=0.95
             xynorm(3,i)=k*dy 
             xynorm(4,i)=xynorm(3,i)+hy
             k=k+1             
          elseif(typbut(i).eq.cadr
     +       .or.typbut(i).eq.comment
     +    )then
            typbut(i)=0 
            affic(i)=.false.
            desbut(i)=.false.
          endif
        enddo
      endif
      end 

