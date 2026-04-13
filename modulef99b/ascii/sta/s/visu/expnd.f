      subroutine expnd(namgen,setnam,nbnam,sznam,mxexp,outfl)
      integer mxexp,outfl
      character*(*) namgen
      character*128 setnam(mxexp)
      integer nbnam,sznam(mxexp)
      include 'td2d.ins'
      integer longg
      external longg
         
c         formats:   %i                      --> format FORTRAN (I)
c                    %dn   n=nombre de digit --> format FORTRAN (In.n)
c     nom= xxxx%iyyyy;1:3     ---> xxxx1yyyy   xxxx2yyyy   xxxx3yyyy
c     nom= xxxx%d3yyyy;1:3    ---> xxxx001yyyy xxxx002yyyy xxxx003yyyy
c     nom= xx%iyy%izz;1:3;1:2 ---> xx1yy1zz xx2yy1zz xx3yy1zz xx1yy2zz xx2yy2zz xx3yy2zz



      integer long
      character*1 n
      character*6 forma(16),cmin(16),cmax(16)
      integer i,j,k,kk,l,pt,mini(16),maxi(16),cur(16),nbf,nbff
      character*256 nom
      integer nbnom,ptnom(0:16)
      


      long=longg(namgen)
c      print*,'expension de "',namgen(1:long),'"'
      
cx      if(index(namgen,'%').gt.0)then
        pt=0
        i=0
        mini(1)=0
        maxi(1)=-1
        nbf=0
        nbff=0
        nbnom=0
        ptnom(nbnom)=0
        nbnom=1
        ptnom(nbnom)=0
        nbnam=0
1       continue
        if(i.lt.long)then
        i=i+1
        if(namgen(i:i).eq.';')then
          i=i+1
          j=index(namgen(i:),':')
          if(j.eq.0)then
            call instxt(outfl,'EXPND:ERROR Il manque : dans le format') #FR
c           call instxt(outfl,'EXPND:ERROR : is missing in format')     #GB
            call afftxt(outfl)
           call dring
            print*,'EXPND:ERROR: Il manque : dans le format'
            return
          endif
          nbff=nbff+1
          cmin(nbff)=namgen(i:i+j-2)
          i=i+j
          j=index(namgen(i:),';')
          if(j.eq.0)then
            cmax(nbff)=namgen(i:)
            i=long
          else
            cmax(nbff)=namgen(i:i+j-2)
            i=i+j-2
          endif
c          print*,'cmin= "',cmin(nbff),'"'
c          print*,'cmax= "',cmax(nbff),'"'
          read(cmin(nbff),'(i3)',err=22)mini(nbff)
          read(cmax(nbff),'(i3)',err=22)maxi(nbff)
c          print*,' mini=',mini(nbff),' maxi=',maxi(nbff)
c          do k=1,nbf
c            print*,k,' format= "',forma(k),'"'
c          enddo
          if(ptnom(nbnom).gt.0)then
c          print*,'nom="',nom(1:ptnom(nbnom)),'"  nbnom=',nbnom
c     +          ,' ptnom=',(ptnom(j),j=1,nbnom)
          endif
          goto 1
        elseif(namgen(i:i).eq.'%')then
          if(namgen(i+1:i+1).eq.'%')then
            ptnom(nbnom)=ptnom(nbnom)+1
            pt=ptnom(nbnom)
            nom(pt:pt)='%'
            i=i+1
            goto 1
           endif
c          %
          nbnom=nbnom+1
          nbf=nbf+1
          ptnom(nbnom)=ptnom(nbnom-1)
          i=i+1
          if(namgen(i:i).eq.'i')then  
c            print*,' integer format i  --->*'
            forma(nbf)='i4'
          elseif(namgen(i:i).eq.'d')then
c            print*,' integer format  in.n ,n est chiffre suivant d'
            n=namgen(i+1:i+1)
            if(lge(n,'0').and.lle(n,'9'))then
              forma(nbf)='i'//n//'.'//n
            else
              call instxt(outfl,'EXPND:ERREUR On attendait un chiffre') #FR
c             call instxt(outfl,'EXPND:ERROR we expect a digit')        #GB
              call afftxt(outfl)
              forma(nbf)='i4'
            endif
            i=i+1
          else
            call instxt(outfl,'EXPND:ERREUR Format inconnu')            #FR
c           call instxt(outfl,'EXPND:ERREUR Unknown format')            #GB
            call afftxt(outfl)
            i=i+1
            forma(nbf)='i4'
          endif
c          print*,' nbf=',nbf,'   format= "',forma(nbf),'"'
          goto 1
        elseif(namgen(i:i).ne.'%')then
          ptnom(nbnom)=ptnom(nbnom)+1
          pt=ptnom(nbnom)
          nom(pt:pt)=namgen(i:i)
c          print*,'nom="',nom(1:pt),'"  nbnom=',nbnom
c     +          ,' ptnom=',(ptnom(j),j=1,nbnom)
          goto 1
        endif
        endif

c        print*,' generation des noms  nbf=',nbf,' nbff=',nbff
c     +        ,' nbnom=',nbnom,' ptnom=',(ptnom(k),k=1,nbnom)
12      continue
        if(nbnom.gt.1)then
          if(ptnom(nbnom).eq.ptnom(nbnom-1))then
            nbnom=nbnom-1
            goto 12
          endif
        endif
        do k=1,nbf
          cur(k)=mini(k)
c          print*,k,' format= "',forma(k),'"'
c     +                 ,' mini=',mini(k),' maxi=',maxi(k)
        enddo
        pt=ptnom(nbnom)
        if(pt.gt.0)then
c          print*,k,' nom="',nom(1:pt),'"  nbnom=',nbnom
c     +        ,' ptnom=',(ptnom(j),j=1,nbnom)
        endif
        if(nbf.ne.nbff)then
          call instxt(outfl,'EXPND:ERROR pas le meme nombre de formats')#FR
          call instxt(outfl,'   et de champs de variations?')           #FR
c         call instxt(outfl,'EXPND:ERROR not same number of formats')   #GB
c         call instxt(outfl,'   and  variations fields?')               #GB
          call afftxt(outfl)
          return
        endif
11      continue
        if(nbnam.ge.mxexp)then
          call instxt(outfl,'EXPND: ERROR trop de noms de generes')     #FR
c         call instxt(outfl,'EXPND: ERROR too many names')              #GB
          goto 22
        endif
        nbnam=nbnam+1
c       cree un nom   nbnam   complet
c        do k=1,nbf
c          print*,k,' format= "',forma(k),'"'
c     +     ,' mini=',mini(k),' cur=',cur(k),' maxi=',maxi(k)
c        enddo
        l=1
        sznam(nbnam)=1
        setnam(nbnam)=' '
        do kk=1,max(nbnom,nbf)
          if(kk.le.nbnom)then
           if(ptnom(kk).gt.0)then
           if(ptnom(kk-1)+1.le.ptnom(kk))then
            setnam(nbnam)(sznam(nbnam):)=nom(ptnom(kk-1)+1:ptnom(kk))
            sznam(nbnam)=sznam(nbnam)+ptnom(kk)-ptnom(kk-1)
           endif
           endif
          endif
          if(kk.le.nbf)then
            write(setnam(nbnam)(sznam(nbnam)+1:),'('//forma(kk)//')')
     +              cur(kk)
          endif
          sznam(nbnam)=sznam(nbnam)+5
        enddo
c        print*,'nbnam=',nbnam
c     +        ,' setnam="',setnam(nbnam)(1:sznam(nbnam)),'"'
        if(nbf.ge.1)then
          cur(nbf)=cur(nbf)+1
        else
          goto 22
        endif
33      continue
        do i=1,nbf
          if(cur(i).gt.maxi(i))then
            cur(i)=mini(i)
            if(i.eq.1)goto 22
            cur(i-1)=cur(i-1)+1
            goto 33
          endif  
        enddo
        goto 11
22      continue


        if(nbnam.le.0)then
          call instxt(outfl,'EXPND:WARNING Pas de noms de genere?')     #FR
c         call instxt(outfl,'EXPND:WARNING No name are generated?')     #GB
          call afftxt(outfl)
        endif
        do i=1,nbnam
          k=0
          sznam(i)=longg(setnam(i))
          do j=1,sznam(i)
            setnam(i)(j-k:j-k)=setnam(i)(j:j)
            if(setnam(i)(j:j).eq.' ')then
              k=k+1
            endif
          enddo
          sznam(i)=sznam(i)-k
c          print*,i,' setnam="',setnam(i)(1:sznam(i)),'"'
        enddo
cx      else
cx        nbnam=1
cx        setnam(1)=namgen
cx        sznam(1)=long
cx      endif
      end
