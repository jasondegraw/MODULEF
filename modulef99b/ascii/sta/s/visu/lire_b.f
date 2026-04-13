      subroutine lire_b(pto,nomfic,status)
      integer pto,status
      character*(*) nomfic
c     lit un objet de type B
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
      external find_obj,creer_obj
      integer find_obj,creer_obj
c ======================================================================
      integer i,k,ki,kj,nfic1,long,nb,nbch,pt,pto2
      character*256 buf
      real t(3,3),modul  
      logical exst,do_modul
          
      lnamobj(pto)=0
      long=len(nomfic)
      namobj(pto)=nomfic(1:long)
      dimobj(pto)=3
      nbcobj(pto)=1
      typage(pto)=solu_som
      status=0
      call instxt(outfil,'Nom du fichier de la solution :"'             #FR
c     call instxt(outfil,'Name of the solution file :"'                 #GB
     +         //namobj(pto)(1:long) // '.bb"')
      inquire(file=namobj(pto)(1:long)//'.bb',exist=exst)
      if(.not. exst)then
        call instxt(outfil,'LIRE B: Fichier inexistant:'                #FR
c       call instxt(outfil,'LIRE B: inexistant file:'                   #GB
     +        //namobj(pto)(1:long)//'.bb')
        call afftxt(outfil)
        call dring
        status=1
        return
      endif
      call trunit(nfic1)   
      call ouvrir(nfic1,namobj(pto)(1:long)//'.bb','OLD,FORMATTED',0
     +    ,status)
      if(status.ne.0)then
        print*,'LIRE B:ERREUR a l''ouverture de la solution  "'         #FR
c       print*,'LIRE B:ERROR while opening the solution file  "'        #GB
     + //  namobj(pto)(1:long)//'.bb"  status=',status
        call instxt(outfil,
     +   'LIRE B:ERREUR a l''ouverture de la solution  "'               #FR
c    +   'LIRE B:ERROR while opening the solution file  "'              #GB
     + //  namobj(pto)(1:long)//'.bb"' )
        call afftxt(outfil)
        call dring
        return
      endif
c     lecture  de la dimension et du nombre de champs et de la taille et du typage
c       (topo=0,  solu_elm=1, solu_som=2)
      read(nfic1,*,err=989,end=990)
     +        dimobj(pto),nbcobj(pto),nb,typage(pto)
      goto 1
989   continue
      call instxt(outfil,'Pas de typage dans lecture 1ere ligne')       #FR
c     call instxt(outfil,'No type in the first line reading')           #GB
      call instxt(outfil,'   Par defaut, on prend solution aux sommets')#FR
c     call instxt(outfil,'   By default, we consider solution on edges')#GB
      call afftxt(outfil)
      typage(pto)=solu_som
1     continue
      nbch=nbcobj(pto)
      if(nbch.eq.1)then
        typobj(pto)='scal'
      elseif(nbch.eq.dimobj(pto))then
        typobj(pto)='vect'
      elseif(nbch.eq.dimobj(pto)**2)then
        typobj(pto)='tens'
      elseif(nbch.eq.dimobj(pto)*(dimobj(pto)+1)/2)then
        typobj(pto)='tens'    ! tenseur symetrique
        nbcobj(pto)=dimobj(pto)**2  ! nombre de champs que l'on memorisera
      else
        typobj(pto)='XXXX'
        call instxt(outfil,'Type de la solution = indefini')            #FR
c       call instxt(outfil,'Undefined solution type')                   #GB
        write(buf,'(a,i1,a,i2)')
     +         ' dimobj=',dimobj(pto),' nbchamps=',nbcobj(pto)
        call instxt(outfil,buf)
        call afftxt(outfil)
        call dring
        print*,' dimobj=',dimobj(pto),' nbchamps=',nbcobj(pto)
      endif
      if(typage(pto).eq.solu_elm)then
        nbeobj(pto)=nb
        nbsobj(pto)=0
      else
        nbsobj(pto)=nb
        nbeobj(pto)=0
      endif
      k=find_obj(nomfic(1:long)
     +           ,typobj(pto),typage(pto),dimobj(pto))
      if(k.gt.0)then
        close(nfic1)
        call instxt(outfil,
     +'L''objet "'//namobj(pto)(1:long)//'" est deja present.')         #FR
c    +'Object "'//namobj(pto)(1:long)//'" is still here.')              #GB
        call instxt(outfil,'Avec comme type: "'//typobj(pto)//'"')      #FR
c       call instxt(outfil,'With type: "'//typobj(pto)//'"')            #GB
        call afftxt(outfil)
        call dring
        status=1
        return  ! l'objet existe deja 
      endif

      call aldyalc(m,nbcobj(pto)*nb,adsol(pto),'lire_b adsol')      ! solution 
        if(adsol(pto).le.0)goto 20000 
      lnamobj(pto)=long   ! si tout bon on affecte la longueur du nom 
      extrem(1,1,pto)=infini    ! extremas de la solution 
      extrem(2,1,pto)=-infini
      read(nfic1,*,err=998,end=999)
     + ((xm(adsol(pto)+(i-1)*nbcobj(pto)+k-1 ),k=1,nbch),i=1,nb)
      if(nbch.ne.nbcobj(pto))then   ! tenseur symetriques
        do i=1,nb
          k=0
          pt=adsol(pto)+(i-1)*nbcobj(pto)
          do ki=1,dimobj(pto)
            do kj=ki,dimobj(pto)
              k=k+1
              t(ki,kj)=xm(pt+k-1)
              if(ki.ne.kj) t(kj,ki)=t(ki,kj)
            enddo
          enddo
          k=0
          do ki=1,dimobj(pto)
            do kj=1,dimobj(pto)
              k=k+1
              xm(pt+k-1)=t(ki,kj)
            enddo
          enddo
        enddo
      endif
      do i=1,nb
        if(nbcobj(pto).eq.1)then ! solution scalaire 
          extrem(1,1,pto)=
     +          min(extrem(1,1,pto),xm(adsol(pto)+i-1) )
          extrem(2,1,pto)=
     +          max(extrem(2,1,pto),xm(adsol(pto)+i-1) )
        endif
      enddo
      close(nfic1)
      call instxt(outfil,'Fin de la lecture de la solution')            #FR
c     call instxt(outfil,'End of the solution read')                    #GB
cx      call aldyimc(m)
      do_modul=.false.
      if(typobj(pto) .eq. 'vect')then ! si solution vectorielle
!       on essaie de creer solution scalaire == module du vecteur
        k=find_obj(namobj(pto)(1:long)//'.modul' 
     +           ,'scal',typage(pto),1)
        do_modul= k.le.0 ! si la solution n'existe pas deja
      endif

      if(do_modul)then
!       creation de la solution scalaire module du vecteur
        call instxt(outfil,'LIRE_B: Creation du modul du vecteur')      #FR
c       call instxt(outfil,'LIRE_B: Creation of the vector modul')      #GB
        call afftxt(outfil)
        pto2 = creer_obj(namobj(pto)(1:long)//'.modul' , 'scal'
     +            , typage(pto) , 1)
        if(pto2.le.0)then
          call instxt(outfil,'LIRE_B:MODUL:ERREUR: Abandon')            #FR
c         call instxt(outfil,'LIRE_B:MODUL:ERROR: We leave')            #GB
          call afftxt(outfil)
          call dring
          return  ! on ne peur creer le modul
        endif
        nbcobj(pto2)=1  ! nombre de champs de la solution
        nbsobj(pto2)=nbsobj(pto)  ! solution aux sommets
        nbeobj(pto2)=nbeobj(pto)  ! solution aux elements 
        call aldyalc(m,nb,adsol(pto2),'lire_c adsol MODUL')
        if(adsol(pto2).le.0)then
          call instxt(outfil,'LIRE B:MODUL:ERREUR D''ALLOCATION:')      #FR
c         call instxt(outfil,'LIRE B:MODUL ALLOCATION ERROR:')          #GB
          call afftxt(outfil)
          return
        endif
        do i=1,nb
          modul=0.
          do k=1,nbch
            modul=modul + xm(adsol(pto)+(i-1)*nbch+k-1)**2
          enddo
          xm(adsol(pto2)+i-1)=sqrt(modul)
        enddo
      endif
      return

999   continue
      buf='               END OF FILE dans lecture de la solution'      #FR
c     buf='               END OF FILE while reading solution'           #GB
      call instxt(outfil,buf)
      write(buf,'(a,i6)') ' Enregistrement numero:',i                   #FR
c     write(buf,'(a,i6)') ' Record number:',i                           #GB
      goto 10000
998   continue
      buf='               ERREUR dans lecture de la solution'           #FR
c     buf='               ERROR while reading solution'                 #GB
      call instxt(outfil,buf)
      write(buf,'(a,i6)') ' Enregistrement numero:',i                   #FR
c     write(buf,'(a,i6)') ' Record number:',i                           #GB
      goto 10000
990   continue
      buf='               END OF FILE dans lecture 1ere ligne'          #FR
c     buf='               END OF FILE while reading first solution line'#GB
      goto 10000

10000 continue
      close(nfic1)
      call instxt(outfil,'LIRE B A DETECTE UNE ERREUR:')                #FR
c     call instxt(outfil,'LIRE B DETECT A ERROR:')                      #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      call dring
      status=1
      return
20000 continue ! erreurs d'allocation 
      call instxt(outfil,'LIRE B A DETECTE UNE ERREUR D''ALLOCATION:')  #FR
c     call instxt(outfil,'LIRE B DETECT A ALLOCATOR ERROR:')            #GB
      call afftxt(outfil)
      call dring
      status=1
      end
