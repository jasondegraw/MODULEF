      subroutine lire_bl(pto,nomfic,status)
      integer pto,status
      character*(*) nomfic
c     lit un objet de type B etendu
c   in:
c     pto = adresse de l'objet
c   out:
c     doit mettre a jour:
c       lnamobj(pto)  = nombre de caractere du nom de l'objet
c       namobj(pto)   = nom de l'objet
c       dimobj(pto)         = dimension de l'espace de l'objet 2|3 
c       typobj(pto)         = type des donnees ( SCAL, VECT, TENS )
c       typage(pto)         = type des donnees: solu_som | solu_elm 
c                              car la solution peut se mettre en parallele 
c                              soit sur les NBEOBJ elements soit sur les NBSOBJ sommets
c       nbsobj(maxobj)      = nombre de points de l'objet 
c       nbeobj(pto)         = nombre d'elements de l'objet 
c       nbcobj(maxobj)      = nombre de champs de la solution 
c       adsol(pto)          = adresse dans M du tableau de la solution
c       extrem(1,1,pto),extrem(2,1,pto) extremas de la solution si elle est scalaire
      include 'td2d.ins'
      include 'bds.ins'
      external find_obj,longg,creer_obj
      integer find_obj,longg,creer_obj 
      external rinfo
      real rinfo
c ======================================================================
      integer i,j,k,ki,kj,nfic1,long,nb,pt,dim,typag,lbuf,index,lbloc
      integer nbtypes,types(maxobj),pointers(maxobj),bloc,dbloc
      character*6 extend(maxobj)
      integer lextend(maxobj)
      character*256 buf,namsol
      real t(3,3),grand,petit
      logical exst
          
      long=len(nomfic)
      namsol=nomfic(1:long)
      status=0
      nbtypes=0
      grand=rinfo('GRAND')
      petit=rinfo('PETIT')
      do i=1,maxobj
        types(i)=0
        pointers(i)=0
        extend(i)='      '
        lextend(i)=2
      enddo
      call instxt(outfil,'Nom du fichier general de la solution :"'     #FR
c     call instxt(outfil,'Name of the general solution file :"'         #GB
     +         //namsol(1:long) // '.BB"')
      inquire(file=namsol(1:long)//'.BB',exist=exst)
      if(.not. exst)then
        call instxt(outfil,'LIRE BLEC: Fichier inexistant:'             #FR
c       call instxt(outfil,'LIRE BLEC: inexistant file:'                #GB
     +        //namsol(1:long)//'.BB')
        call dring
        status=1
        goto 30000
      endif
      call trunit(nfic1)   
      call ouvrir(nfic1,namsol(1:long)//'.BB','OLD,FORMATTED',0
     +    ,status)
      if(status.ne.0)then
        print*,'LIRE BLEC:ERREUR a l''ouverture de la solution  "'      #FR
c       print*,'LIRE BLEC:ERROR while opening the solution file  "'     #GB
     + //  namsol(1:long)//'.BB"  status=',status
        call instxt(outfil,
     +   'LIRE BLEC:ERREUR a l''ouverture de la solution  "'            #FR
c    +   'LIRE BLEC:ERROR while opening the solution file  "'           #GB
     + //  namsol(1:long)//'.BB"' )
        goto 30000
      endif
c     lecture  de la dimension
c     du nombre de types et des types  ( 1=scal, 2=vect, 3=mat_sym, 4=mat )
c     du nombre de solutions
c     du typage   (topo=0,  solu_elm=1, solu_som=2)
      read(nfic1,*,err=989,end=990)
     +        dim,nbtypes,(types(i),i=1,nbtypes),nb,typag
      goto 1
989   continue
      call instxt(outfil,'LIRE_BL: Pas de typage dans lecture ligne 1') #FR
c     call instxt(outfil,'LIRE_BLEC: No type in the first line reading')#GB
      call instxt(outfil,'   Par defaut, on prend solution aux sommets')#FR
c     call instxt(outfil,'   By default, we consider solution on edges')#GB
      call afftxt(outfil)
      typag=solu_som
1     continue
      print*,' dim=',dim,' nbtypes=',nbtypes
     +      ,' types=',(types(i),i=1,nbtypes),' nb=',nb,' typag=',typag
c     calcule de la longueur du bloc de lecture
      bloc=0
      dbloc=0
      lbloc=0
      do i=1,nbtypes
        if(types(i).eq.1)then  ! scalair
          lbloc=lbloc+1
          extend(i)(1:2)='_s'
        elseif(types(i).eq.2)then  ! vecteur
          lbloc=lbloc+dim
          extend(i)(1:2)='_v'
        elseif(types(i).eq.3)then  ! matrice symetrique
          lbloc=lbloc+dim*(dim+1)/2
          extend(i)(1:2)='_t'
        elseif(types(i).eq.4)then  ! matrice pleine
          lbloc=lbloc+dim**2
          extend(i)(1:2)='_m'
        else ! inconnu
          call instxt(outfil,'Type de la solution = indefini')
          write(buf,'(a,i3,a,i1,a,i2)')
     +    'i=',i,' Type inconnu? dim=',dim,' type=',types(i)
          call instxt(outfil,buf)
          print*,buf
          goto 30000
        endif
        write(extend(i)(3:6),'(i4)') i
        lextend(i)=2+longg(extend(i)(3:6))
      enddo
      lnamobj(pto)=0  ! libere pto
      do i=1,nbtypes
        buf=namsol(1:long)//extend(i)(1:lextend(i))
        lbuf=longg(buf)
        if(types(i).eq.1)then  ! scalair
          pointers(i)=creer_obj(buf(1:lbuf),'scal',typag,dim)
        elseif(types(i).eq.2)then  ! vecteur
          pointers(i)=creer_obj(buf(1:lbuf),'vect',typag,dim)
        elseif(types(i).eq.3)then  ! matrice symetrique
          pointers(i)=creer_obj(buf(1:lbuf),'tens',typag,dim)
        elseif(types(i).eq.4)then  ! matrice pleine
          pointers(i)=creer_obj(buf(1:lbuf),'tens',typag,dim)
        endif
        if(pointers(i).le.0)then
          call instxt(outfil,'LIRE_BL: ERREUR CREATION: Abandon')       #FR
c         call instxt(outfil,'LIRE_BL: ERROR WHILE CREATION: we leave') #GB
          goto 30000
        endif
        print*,' i=',i,' nam="'
     +        ,namobj(pointers(i))(1:lnamobj(pointers(i)))
     +        ,'"  typobj="',typobj(pointers(i)),'"'
      enddo
      pto=pointers(1)
      do i=1,nbtypes
        if(types(i).eq.1)then      ! scalair
          nbcobj(pointers(i))=1       ! nombre de champs de la solution
          call aldyalc(m,nb,adsol(pointers(i)),'lire_bl adsol scal')      ! solution 
        elseif(types(i).eq.2)then  ! vecteur
          nbcobj(pointers(i))=dim     ! nombre de champs de la solution
          call aldyalc(m,nb*dim,adsol(pointers(i)),'lire_bl adsol vect')      ! solution 
        elseif(types(i).eq.3)then  ! matrice symetrique
          nbcobj(pointers(i))=dim**2  ! nombre de champs de la solution
          call aldyalc(m,nb*dim**2,adsol(pointers(i))
     +                                 ,'lire_bl adsol mat sym')      ! solution 
        elseif(types(i).eq.4)then  ! matrice pleine
          nbcobj(pointers(i))=dim**2  ! nombre de champs de la solution
          call aldyalc(m,nb*dim**2,adsol(pointers(i))
     +                                ,'lire_bl adsol mat plein')      ! solution 
        endif
        if(typag.eq.solu_elm)then
          nbeobj(pointers(i))=nb
          nbsobj(pointers(i))=0
        else
          nbsobj(pointers(i))=nb
          nbeobj(pointers(i))=0
        endif
        if(adsol(pointers(i)).le.0)then
          goto 20000    ! solution 
        endif
      enddo


      do i=1,nbtypes
        extrem(1,1,pointers(i))=infini    ! extremas de la solution 
        extrem(2,1,pointers(i))=-infini
      enddo
      print*,'lbloc=',lbloc,' nb=',nb
      call aldyalc(m,lbloc,bloc,'lire_bl bloc')   ! alloue un bloc de solution  dans bloc
      call aldyalc(m,2*lbloc,dbloc,'lire_bl Dbloc')   ! alloue un bloc de solution DOUBLE  dans bloc
      if(bloc.le.0 .or. dbloc.le.0)then
        goto 20000
      endif
      do j=1,nb  ! pour toutes les solutions
        read(nfic1,*,err=998,end=999)(dm(dbloc+k-1),k=1,lbloc)
        do k=1,lbloc   ! converti en simple precision
          if(abs(dm(dbloc+k-1)) .ge. grand)then
            xm(bloc+k-1) = sign(dble(grand),dm(dbloc+k-1))
          elseif(abs(dm(dbloc+k-1)) .le. petit)then
            xm(bloc+k-1) = 0.0
          else
            xm(bloc+k-1) = dm(dbloc+k-1)
          endif
        enddo
        index=1
        do i=1,nbtypes
          if(types(i).eq.1)then      ! scalair
            pt=adsol(pointers(i))+j-1
            xm(pt)=xm(bloc+index-1)
            extrem(1,1,pointers(i))=
     +                  min(extrem(1,1,pointers(i)),xm(bloc+index-1) )
            extrem(2,1,pointers(i))=
     +                  max(extrem(2,1,pointers(i)),xm(bloc+index-1) )
            index=index+1
          elseif(types(i).eq.2)then  ! vecteur
            pt=adsol(pointers(i))+(j-1)*dim
            do k=1,dim
              xm(pt+k-1)=xm(bloc+index-1)
              index=index+1
            enddo
          elseif(types(i).eq.3)then  ! matrice symetrique
            do ki=1,dim
              do kj=ki,dim
                t(ki,kj)=xm(bloc+index-1)
                index=index+1
                if(ki.ne.kj) t(kj,ki)=t(ki,kj)
              enddo
            enddo
            k=0
            pt=adsol(pointers(i))+(j-1)*dim*dim
            do ki=1,dim
              do kj=1,dim
                k=k+1
                xm(pt+k-1)=t(ki,kj)
              enddo
            enddo
          elseif(types(i).eq.4)then  ! matrice pleine
            pt=adsol(pointers(i))+(j-1)*dim*dim
            do k=1,dim*dim
              xm(pt+k-1)=xm(bloc+index-1)
              index=index+1
            enddo
          endif
        enddo
      enddo
      if(bloc.gt.0)call aldydl(m,bloc)
      if(dbloc.gt.0)call aldydl(m,dbloc)
      close(nfic1)
      call instxt(outfil,'Fin de la lecture')
cx      call aldyimc(m)
      return

999   continue
      buf='               END OF FILE dans lecture de la solution'      #FR
c     buf='               END OF FILE while reading solution'           #GB
      call instxt(outfil,buf)
      write(buf,'(a,i6)') ' Enregistrement numero:',j                   #FR
c     write(buf,'(a,i6)') ' Record number:',j                           #GB
      goto 10000
998   continue
      buf='               ERREUR dans lecture de la solution'           #FR
c     buf='               ERROR while reading solution'                 #GB
      call instxt(outfil,buf)
      write(buf,'(a,i6)') ' Enregistrement numero:',j                   #FR
c     write(buf,'(a,i6)') ' Record number:',j                           #GB
      goto 10000
990   continue
      buf='               END OF FILE dans lecture 1ere ligne'          #FR
c     buf='               END OF FILE while reading first solution line'#GB
      goto 10000

10000 continue
      close(nfic1)
      call instxt(outfil,'LIRE BL A DETECTE UNE ERREUR:')               #FR
c     call instxt(outfil,'LIRE BL DETECT A ERROR:')                     #GB
      call instxt(outfil,buf)
      print*,buf
      goto 30000
20000 continue ! erreurs d'allocation 
      call instxt(outfil,'LIRE BL A DETECTE UNE ERREUR D''ALLOCATION:') #FR
c     call instxt(outfil,'LIRE BL DETECT A ALLOCATOR ERROR:')           #GB
30000 continue
      call afftxt(outfil)
      call dring
      status=1
      do i=1,nbtypes
        if(pointers(i).gt.0)then
          lnamobj(pointers(i))=0
        endif
      enddo
      end
