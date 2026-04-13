      subroutine aff_3d(ptf,bbeta)
      integer ptf  ! pointeur sur la fenetre 
      real bbeta   ! angle beta de visualisation 3 d 
      include 'td2d.ins'
      include 'bds.ins'
      external stereo,creer_obj,scal
      integer stereo,creer_obj
c ======================================================================
      integer i,j,pto,ptoc,ptso,colfnd,coltxt,nbso,i1,i2,i3,i4,i5
      integer anelm,acrit,anfac,abary,solut(3),apocc,pttl
      integer aprov   ! adresse tableau des provenances des faces
c                       ( elm_entier, elm_section, elm_ vol_iso,deformee)
      integer ascoor  ! adresse tableau des coordonnees des faces coupees 
      integer assolu1  ! adresse tableau des solutions associees aux faces coupees 
      integer assolu2  ! adresse tableau des solutions associees aux faces coupees 
      integer assolu3  ! adresse tableau des solutions associees aux faces coupees 
      integer asncso  ! adresse tableau du nombre de champs des solutions associees aux faces coupees 
      integer psolu   ! pointeur courant pour les solutions 
      integer pecur   ! pointeur courant pour les coordonnees 
      integer aplcur  ! pointeur sur les lignes de courants
      integer lmax,llmax,nbsol(3),nbcsol(3),mini,maxi,step
      integer couper,coul1,coul2
      real  sx,sy,sz,dx,dy,dz,dd
      real ecart  !ecart pupilaire dans l'espace utilisateur
      integer attv(4,maxiso+maxbas+2)
      integer xflg,xrefs(4),nue,nuf,typ,typag(3),dim
      integer xsom(4),xvoi(4),xrefe,xreff(10)
      integer xpto,xpts(3),xnbc(3),xtyp(3),sav(3),status
      integer nusf(3,4) ! numero des 3 sommets d'une face 
      real msq(4)
      integer hcod,nhcod,arets,ns
      double precision angle
      data xflg/-1/
      data xrefs/4*0/
      data xrefe/0/
      data xreff/10*0/
      data xvoi/4*0/
      data xsom/1,2,3,4/
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      
      call  colbut(ptecran,colfnd,coltxt)
      call clip(.true.)             ! Clipping 2d 
      call clip3(.true.,.true.)     ! Clippings 3d (cotes et profondeur ) 
cx      call masqu3(masque(5,ptf),masque(6,ptf)) ! definition des profondeurs
      if(alpha(ptf).gt.0.)then
        call nopers(.false.)          ! Demande perspective 
        call prspct(alpha(ptf),bbeta) ! Angles de perspectives 
      else ! projection orthogonale 
        call nopers(.true.)          ! Demande pas de perspective 
c       masque non deformant
        call qmsq(masque(1,ptf),f(1,ptf),msq)
        dx=0.5*(msq(2)-msq(1))
        dy=0.5*(msq(4)-msq(3))
        msq(1)=-dx
        msq(2)= dx
        msq(3)=-dy
        msq(4)= dy
        call masqu2(msq(1),msq(2),msq(3),msq(4))
      endif
      if(stere)then
        dd=0.
        do i=1,3
          dd=dd+(pobs(i,ptf)-pvu(i,ptf))**2
        enddo
        dd=sqrt(dd)
        angle=alpha(ptf)/20.d0
        ecart=dd*tan(angle)
        i=stereo(stere,ecart)
        call setcol(1.,1.,1.)
      else
        ecart=1.
        i=stereo(stere,ecart)
      endif

      call push                           ! Debut de transformation   
        call nrmlst(pobs(1,ptf),pobs(2,ptf),pobs(3,ptf)
     +            ,pvu(1,ptf), pvu(2,ptf), pvu(3,ptf),verti(ptf))
      call prepar                   ! Preparation a la visualisation   
      i1=0
      i2=0
      i3=0
      i4=0
      i5=0
cx      if(cutbd(ptf).ne.coupe.and.sviso(ptf).ne.volumes_iso
cx     +.and.itrsdb(2,ptf).eq.vecteur.and.affichage.eq.oui)then
      if(itrsdb(2,ptf).eq.vecteur.and.affichage.eq.oui)then
        ptoc=ptocc(ptf)    ! pointeur sur occurence 
        do while(ptoc .gt. 0)    ! pour tous les objets de la fenetre 
          pto=ptobj(ptoc)
          ptso=ptsolu(2,ptoc)
          if(ptso.gt.0)then
            if(typage(ptso).eq.solu_som)then    ! solution aux sommets
              i4= i4 + nbeobj(pto)     ! pour allocation des lignes de courant
              i5=i5+1
              call aldyalc(m,nbeobj(pto),ptlcur(ptoc),'aff_3d ptlcur')    ! tableau des adresses des elements 
                                                         !  dans le tableau anelm
              if(ptlcur(ptoc).le.0)then
                print*,'AFF_3D:erreur allocateur pour lignes de courant'#FR
c               print*,'AFF_3D:error in allocating stream lines'        #GB
                goto 20000
              endif
              do i=1,nbeobj(pto)
                m(ptlcur(ptoc)+i-1)=0
              enddo
            else
              ptlcur(ptoc)=0
            endif
          endif
          ptoc=nxtocc(ptoc)
        enddo
      endif

      call aldymx(m,lmax) ! taille du + grand tableau d'allouable 
      print*,'AFF_3D: total lmax=',lmax
      lmax=(lmax-32) - 40*(i4+32)
      dim=dimfen(ptf) ! dimension de l'objet 
c     recherche de la taille maxi des solutions
      llmax=1
      ptoc=ptocc(ptf)    ! pointeur sur occurence 
      do while(ptoc .gt. 0)        ! pour tous les objets de la fenetre 
        pto=ptobj(ptoc)
        llmax=llmax+max(4*nbsobj(pto),nbeobj(pto))
        ptoc=nxtocc(ptoc)
      enddo
      if(itrsdb(1,ptf).ne.no_interprete)then
        i1=1
      endif
      if(itrsdb(2,ptf).ne.no_interprete)then
        i2=1
      endif
      if(itrsdb(3,ptf).ne.no_interprete)then
        i3=1
      endif
      lmax=lmax-(14+i1+dim*i2+(dim**2)*i3+i5)*(2+32) ! retire 12 fois la place perdue a chaque allocations 
      if(cutbd(ptf).eq.coupe.or.sviso(ptf).eq.volumes_iso)then
        lmax=lmax/(14+i1+dim*i2+(dim**2)*i3+i5) 
      else
        lmax=lmax/(10+i1+dim*i2+(dim**2)*i3+i5)
      endif
      lmax=max(lmax,llmax)
      print*,'AFF_3D: lmax=',lmax,' llmax=',llmax 
      if(affichage.eq.generation)then
        llmax=1
        ptoc=ptocc(ptf)    ! pointeur sur occurence 
        do while(ptoc .gt. 0)    ! pour tous les objets de la fenetre 
          pto=ptobj(ptoc)
          llmax=max(llmax,4*nbsobj(pto),nbeobj(pto))
          ptoc=nxtocc(ptoc)
        enddo
        call aldymx(m,lmax) ! taille du + grand tableau d'allouable 
        lmax=(lmax-32) - 40*(i4+32)
        lmax=lmax-(45+i1+dim*i2+(dim**2)*i3+i5)*(2+32) ! retire 12 fois la place perdue a chaque allocations 
        lmax=lmax/(45+i1+dim*i2+(dim**2)*i3+i5) 
        print*,'AFF_3D: generation ponderee  lmax=',lmax
        lmax=min(lmax,2*llmax)
        print*,'AFF_3D: generation  lmax=',lmax
      endif
      apocc=0
      anelm=0
      anfac=0
      acrit=0
      abary=0
      aprov=0
      ascoor=0
      assolu1=0
      assolu2=0
      assolu3=0
      asncso=0
      aplcur=0
c     tableaux des elements a afficher ( PECUR )
      call aldyalc(m,lmax,apocc,'aff_3d apocc')    ! pt sur occurence:
                                   ! si > 0 then occurence vrais
                                   !        else abs(pocc) pointe sur scoor et ssolu et sncso 
                                   !              nelm = type ( triangle | quadrangle ) 
                                   !              nfac = typage ( solu_elm|  solu_som ) 
        if(apocc.le.0)then
          print*,'erreur allocateur pour apocc'
          goto 20000 
        endif
      call aldyalc(m,lmax,anelm,'aff_3d anelm')    ! numero d'element  a afficher dans l'objet de l'occurence
        if(anelm.le.0)then
          print*,'erreur allocateur pour anelm'
          goto 20000 
        endif
      call aldyalc(m,lmax,anfac,'aff_3d anfac')    ! numero de face a afficher dans l'element 
        if(anfac.le.0)then
          print*,'erreur allocateur pour anfac'
          goto 20000 
        endif
      call aldyalc(m,lmax,acrit,'aff_3d acrit')    ! criter ( distance a l'obs de la face a afficher)  
        if(acrit.le.0)then
          print*,'erreur allocateur pour acrit'
          goto 20000 
        endif
      call aldyalc(m,dim*lmax,abary,'aff_3d abary')  !  barycentre  
        if(abary.le.0)then
          print*,'erreur allocateur pour abary'
          goto 20000 
        endif
      call aldyalc(m,lmax,aprov,'aff_3d aprov')    ! provenance de la facette: 
                                   ! elm_entier elm_section elm_vol_iso deformee
        if(aprov.le.0)then
          print*,'erreur allocateur pour aprov'
          goto 20000 
        endif
      if(i5.gt.0)then
        call aldyalc(m,lmax,aplcur,'aff_3d aplcur')  !   adresses des lignes de courants
        if(aplcur.le.0)then
          print*,'erreur allocateur pour aplcur'
          goto 20000 
        endif
        do i=0,lmax-1
          m(aplcur+i)=0
        enddo
      endif
      if(cutbd(ptf).eq.coupe.or.sviso(ptf).eq.volumes_iso)then
c       tableaux pour section | elements coupes | iso-volumique  ( PSOLU)
        call aldyalc(m,dim*lmax,ascoor,'aff_3d ascoor')        ! coordonnees 
          if(ascoor.le.0)then
            print*,'erreur allocateur pour ascoor'
            goto 20000 
          endif
        call aldyalc(m,lmax,asncso,'aff_3d,asncso')            ! nombre de champs de la solution 
          if(asncso.le.0)then
            print*,'erreur allocateur pour asncso'
            goto 20000 
          endif
        if(i1.gt.0)then
          call aldyalc(m,lmax,assolu1,'aff_3d assolu1')   ! solution 
            if(assolu1.le.0)then
              print*,'erreur allocateur pour assolu1'
              goto 20000 
            endif
        else
          assolu1=1 ! pour ne pas trapper 
        endif
        if(i2.gt.0)then
          call aldyalc(m,lmax*3,assolu2,'aff_3d assolu2')   ! solution 
            if(assolu2.le.0)then
              print*,'erreur allocateur pour assolu2'
              goto 20000 
            endif
        else
          assolu2=1 ! pour ne pas trapper 
        endif
        if(i3.gt.0)then
          call aldyalc(m,lmax*9,assolu3,'aff_3d assolu3')   ! solution 
            if(assolu3.le.0)then
              print*,'erreur allocateur pour assolu3'
              goto 20000 
            endif
        else
          assolu3=1 ! pour ne pas trapper 
        endif
      else
        ascoor=1  ! adresses bidon pour ne pas trapper 
        assolu1=1
        assolu2=1
        assolu3=1
        asncso=1
      endif
      call instxt(outfil,'Generation des elements visibles')            #FR
c     call instxt(outfil,'Generation of visible elements')              #GB
      call afftxt(outfil)
      pecur=0 ! remplissage des tableaux // elements
      psolu=0 ! remplissage des solutions 
      ptoc=ptocc(ptf)    ! pointeur sur occurence 
1     continue        ! pour tous les objets de la fenetre 
      if(ptoc.gt.0)then
       pto=ptobj(ptoc)
       do nbso=1,3
         sav(nbso)=itrsdb(nbso,ptf)
         nbcsol(nbso)=0     ! nombre de champs de la solution
         nbsol(nbso)=0      ! nombre d'elements de la solution
         solut(nbso)=1      ! adresse de la solution 
         xpts(nbso)=1       ! adresse solution coupe
       enddo
       xpto=0    ! adresse objet coupe
       if(affichage.eq.generation)then
         if(g_sect.eq.0)then   ! section   ( la dimension diminue de 1  )
           xpto=creer_obj(namobj(pto)(1:lnamobj(pto))//'.cut'
     +          ,typobj(pto),typage(pto),dimobj(pto)-1)
         else                  ! coupe
           xpto=creer_obj(namobj(pto)(1:lnamobj(pto))//'.cut'
     +               ,typobj(pto),typage(pto),dimobj(pto))
         endif
         if(xpto.le.0)then
           call instxt(outfil,
     +     'GENERATION:ERREUR XPTO :Tous les noms sont occupes')        #FR
c    +     'GENERATION:ERREUR XPTO :No more room for names')            #GB
           call afftxt(outfil)
           call dring
           affichage=oui
           goto 30000
         endif
       endif
       if(itrsdb(1,ptf).ne.no_interprete.or.
     +    itrsdb(2,ptf).ne.no_interprete.or.
     +    itrsdb(3,ptf).ne.no_interprete)then    ! topo + solution (elm|som )
         do nbso=1,3
           ptso=ptsolu(nbso,ptoc)
           if(ptso.gt.0.and.itrsdb(nbso,ptf).ne.no_interprete)then  ! topologie + solution 
             if(typage(ptso).eq.solu_som)then    ! solution aux sommets
               nbcsol(nbso)=nbcobj(ptso)      ! nombre de champs de la solution
               nbsol(nbso)=nbsobj(ptso)       ! nombre d'elements de la solution
               solut(nbso)=adsol(ptso)        ! adresse de la solution 
             else     ! solution aux elements 
               nbcsol(nbso)=nbcobj(ptso)     ! nombre de champs de la solution
               nbsol(nbso)=nbeobj(ptso)      ! nombre d'elements de la solution
               solut(nbso)=adsol(ptso)       ! adresse de la solution 
             endif
             if(affichage.eq.generation)then
                 if(g_sect.eq.0)then   ! section  la dimension diminue
                   call instxt(outfil,
     +                        'Generation de la section topo + solut')  #FR
c    +                        'Generation of the section topo + solut') #GB
                   xpts(nbso)=creer_obj(namobj(ptso)(1:lnamobj(ptso))
     +                //'.cut',typobj(ptso),typage(ptso)
     +                ,max(1,dimobj(ptso)-1))
                 else                  ! coupe
                   call instxt(outfil,
     +                         'Generation de la coupe topo + solut')   #FR
c    +                         'Generation of the cut topo + solut')    #GB
                   xpts(nbso)=creer_obj(namobj(ptso)(1:lnamobj(ptso))
     +                //'.cut',typobj(ptso),typage(ptso),dimobj(ptso))
                 endif
cx                 itrsdb(1,ptf)=isovaleurs
                 if(xpts(nbso).le.0)then
                   call instxt(outfil,
     +             'GENERATION:ERREUR XPTS :Tous les noms sont occupes')#FR
c    +             'GENERATION:ERREUR XPTS :No more room for the names')#GB
                   call afftxt(outfil)
                   call dring
                   affichage=oui
                   goto 30000
                 endif
             endif
           endif
         enddo   ! sur nbso
       else     ! topologie  seule
         if(affichage.eq.generation)then
           if(g_sect.eq.0)then      ! section
               call instxt(outfil,'Generation de la section topo')      #FR
c              call instxt(outfil,'Generation of the section topo')     #GB
           else                      ! coupe
               call instxt(outfil,'Generation de la coupe topo')        #FR
c              call instxt(outfil,'Generation of the cut topo')         #GB
           endif
         endif
       endif
       call afftxt(outfil)
c       on entasse dans acrit, abary, anfac, anelm, apocc et asscoor, asssolu
c               les elements a tracer
c         print*,'      aff_3d:  affichage=',affichage
c         print*,' ptf=',ptf,' ptoc=',ptoc,' lmax=',lmax,' pto=',pto
c         print*,' pobs=',pobs(1,ptf)
c         print*,' solut=',solut,' nbcsol=',nbcsol,' nbsol=',nbsol
c         print*,' adcoor=',adcoor(pto),' adsom=',adsom(pto)
c         print*,' advoi=',advoi(pto),' adtyp=',adtyp(pto)
c         print*,' adrefs=',adrefs(pto),' adrefe=',adrefe(pto)
c         print*,' adreff=',adreff(pto),' adflg=',adflg(pto)
c         print*,' nbsobj=',nbsobj(pto),' nbeobj=',nbeobj(pto)    
c         print*,' acrit=',acrit,' abary=',abary,' anfac=',anfac
c         print*,' anelm=',anelm,' apocc=',apocc,' aprov=',aprov
c         print*,' ascoor=',ascoor, ' asncso=',asncso
c         print*,' assolu1=',assolu1,' assolu2=',assolu2
c     +         ,' assolu3=',assolu3
c         print*,' aplcur=',aplcur
c         print*,' ptlcur=',ptlcur(ptoc),' i4=',i4,' i5=',i5

c      print*,xm(adcoor(pto))
c      print*,m(adsom(pto))
c      print*,m(advoi(pto))
c      print*,m(adtyp(pto))
c      print*,m(adrefs(pto))
c      print*,m(adrefe(pto))
c      print*,m(adreff(pto))
c      print*,nbsobj(pto)
c      print*,nbeobj(pto)
c      print*,m(adflg(pto))
c      print*,xm(solut(1))
c      print*,xm(solut(2))
c      print*,xm(solut(3))
c      print*,xm(acrit)
c      print*,xm(abary)
c      print*,m(anfac)
c      print*,m(anelm)
c      print*,m(apocc)
c      print*,m(aprov)
c      print*,xm(ascoor)
c      print*,xm(assolu1)
c      print*,xm(assolu2)
c      print*,xm(assolu3)
c      print*,m(asncso)
c      print*,m(ptlcur(ptoc))
       
       call draw_3d(ptf,ptoc,pobs(1,ptf)
     +      ,xm(adcoor(pto)),m(adsom(pto)),m(advoi(pto)),m(adtyp(pto))
     +      ,m(adrefs(pto))
     +      ,m(adrefe(pto)),m(adreff(pto)),nbsobj(pto),nbeobj(pto)
     +      ,m(adflg(pto)),xm(solut(1)),xm(solut(2)),xm(solut(3))
     +      ,nbcsol,nbsol,xm(acrit),xm(abary)
     +      ,m(anfac),m(anelm),m(apocc),m(aprov),lmax,pecur
     +      ,xm(ascoor),xm(assolu1),xm(assolu2),xm(assolu3),m(asncso)
     +      ,psolu,dim,m)

c       generation des lignes et des points critiques pour chaque occurence
        if(stere)then
          call setcol(1.,1.,1.)
        else
          call setcol(1.,0.,0.)   ! rouge
        endif
        call inqnco(coul1)
        if(stere)then
          call setcol(1.,1.,1.)
        else
          call setcol(1.,0.,1.)   ! magenta
        endif
        call inqnco(coul2)
       if(ptlcur(ptoc).gt.0)then
        if(crivct(ptf))then
         call critical2( ptf,pto,ptoc,dim ,xm(adcoor(pto))
     +   ,m(adsom(pto)),m(advoi(pto)),m(adtyp(pto))
     +   ,nbsobj(pto),nbeobj(pto)
     +   ,xm(solut(2)),nbcsol(2),nbsol(2),coul1,coul2
     +   ,m(ptlcur(ptoc)),m(aplcur),m(anfac),m(anelm),lmax
     +   ,cofvct(ptf)*(10.**echvct(ptf)),vecteur,1)
        endif
       endif


       do nbso=1,3
         itrsdb(nbso,ptf)=sav(nbso)
       enddo
       if(affichage.eq.generation)then 
         nbeobj(xpto)=lmax
         nbsobj(xpto)=lmax
         call alloc_obj(xpto,status)
         if(status.ne.0)then
           print*,'erreur allocateur objet alloc_obj  lmax=',lmax
           goto 20000
         endif
         do nbso=1,3
           ptso=ptsolu(nbso,ptoc)
           xnbc(nbso)=0
           xtyp(nbso)=solu_som
           if(ptso.gt.0)then ! si solution 
             if(g_sect.eq.0)then   ! section  la dimension diminue
               if(nbcobj(ptso).eq.1)then
                 nbcobj(xpts(nbso))=nbcobj(ptso)
               elseif(nbcobj(ptso).eq.3)then
                 nbcobj(xpts(nbso))=dimobj(ptso)-1
               elseif(nbcobj(ptso).eq.9)then
                 nbcobj(xpts(nbso))=(dimobj(ptso)-1)**2
               endif
             else
               nbcobj(xpts(nbso))=nbcobj(ptso)
             endif
             xnbc(nbso)=nbcobj(xpts(nbso))
             if(typage(ptso).eq.solu_som)then
               xtyp(nbso)=solu_som
              call aldyalc(m,xnbc(nbso)*nbsobj(xpto),adsol(xpts(nbso))
     +                 ,'aff_3d adsol som') ! solution
             else
               xtyp(nbso)=solu_elm
              call aldyalc(m,xnbc(nbso)*nbeobj(xpto),adsol(xpts(nbso))
     +                 ,'aff_3d adsol elm') ! solution
             endif
           endif
         enddo
         if(ptsolu(1,ptoc).gt.0
     +  .or.ptsolu(2,ptoc).gt.0
     +  .or.ptsolu(3,ptoc).gt.0)then ! si solution 
           call gen_sec(xpto,pecur,psolu,nbsobj(xpto),nbeobj(xpto)
     +         ,m(apocc),m(adtyp(xpto)),m(adsom(xpto))
     +         ,m(adflg(xpto)),xm(adcoor(xpto))
     +         ,xm(adsol(xpts(1))),xm(adsol(xpts(2))),xm(adsol(xpts(3)))
     +         ,m(anelm),xm(ascoor),xm(assolu1),xm(assolu2),xm(assolu3)
     +         ,dimobj(xpto),xtyp,xnbc(1),xnbc(2),xnbc(3))
           do nbso=1,3
             if(xnbc(nbso).gt.0)then
               if(xtyp(nbso).eq.solu_som)then
                 nbsobj(xpts(nbso))=nbsobj(xpto)
               else
                 nbsobj(xpts(nbso))=nbeobj(xpto)
               endif
               nbeobj(xpts(nbso))=0  
             endif
           enddo
           if(xnbc(1).eq.1)then
             call qextrm(xm(adsol(xpts(1))),nbsobj(xpts(1)),1
     +             ,xpts(1))
           endif
cx           call gen_sec(xpto,pecur,psolu,nbsobj(xpto),nbeobj(xpto)
cx     +         ,m(apocc),m(adtyp(xpto)),m(adsom(xpto))
cx     +         ,m(adflg(xpto)),xm(adcoor(xpto))
cx     +         ,0,xm(1) ,m(anelm),xm(ascoor)
cx     +         ,xm(assolu1),xm(assolu2),xm(assolu3)
cx     +         ,dimobj(xpto),typage(ptso))
         else     ! section topologie seule
           xpts(1)=0
           xpts(2)=0
           xpts(3)=0
           xtyp(1)=solu_som
           xtyp(2)=solu_som
           xtyp(3)=solu_som
           xnbc(1)=0
           xnbc(2)=0
           xnbc(3)=0
           call gen_sec(xpto,pecur,psolu,nbsobj(xpto),nbeobj(xpto)
     +       ,m(apocc),m(adtyp(xpto)),m(adsom(xpto))
     +       ,m(adflg(xpto)),xm(adcoor(xpto))
     +       ,xm(1),xm(1),xm(1),m(anelm),xm(ascoor)
     +       ,xm(assolu1),xm(assolu2),xm(assolu3)
     +       ,dimobj(xpto),xtyp,xnbc(1),xnbc(2),xnbc(3))

         endif
         if(nbeobj(xpto).le.0.or.nbsobj(xpto).le.0)then
           call instxt(outfil,
     +                'WARNING: SECTION VIDE. On ne la genere pas')     #FR
c    +                'WARNING: EMPTY SECTION We do not generate it')   #GB
           call afftxt(outfil)
           call dring
           lnamobj(xpto)=0
           call de_alloc(xpto)
           call pull
           return
         endif
         pecur=0 ! remplissage des tableaux // elements
         psolu=0 ! remplissage des solutions 
c        creation des voisinages
         ns=3
         nhcod=nbeobj(xpto)
         hcod=0
         arets=0
         call aldyalc(m,nhcod,hcod,'aff_3d hcod')       ! hcode 
         if(hcod.le.0)then
           print*,'erreur allocateur pour hcod'
           goto 20000
         endif
         call aldyalc(m,ns*nbeobj(xpto),arets,'aff_3d arets')
         if(arets.le.0)then
           print*,'erreur allocateur pour arets'
           print*,'  dans allocation de arets ',arets
           call aldydl(m,hcod)
           goto 20000
         endif
         call qnu_voisins(ns,nbeobj(xpto),m(adtyp(xpto))
     +        ,m(adsom(xpto))
     +        ,m(advoi(xpto)),m(adrefe(xpto)),nhcod,m(hcod),m(arets)
     +        ,xm(adcoor(xpto)),nbsobj(xpto),dimobj(xpto))
c         print*,'liberation de hcod ',hcod
         call aldydl(m,hcod)
c         print*,'liberation de arets ',arets
         call aldydl(m,arets)
       endif
       ptoc=nxtocc(ptoc)
       goto 1
      endif ! fin du parcourt des objets de la fenetre


      if(affichage.eq.generation)goto 30000 ! libere tout 

      call instxt(outfil,
     + 'Tri en fonction du criter ( distance a l''observateur)')        #FR
c    + 'Sort the  distance from the observer)')                         #GB
      call afftxt(outfil)
c      print*,' aff_3d: pecur=',pecur
c      do j=1,pecur
c        print*,'   ',j,'  dist-obs=',xm(acrit+j-1)
c      enddo
      if(i5.gt.0)then
        call hpi5r3(xm(acrit),m(anfac),m(anelm),m(apocc),m(aprov)
     +         ,m(aplcur)
     +        ,xm(abary),pecur)   ! tri des elements 
      else
        call hpi4r3(xm(acrit),m(anfac),m(anelm),m(apocc),m(aprov)
     +        ,xm(abary),pecur)   ! tri des elements 
      endif
c      print*,'liberation de acrit apres le tri ',acrit
      call aldydl(m,acrit)  ! libere le criter 
      if(qvoir(ptf).eq.faces_cachees)then
        mini=1
        maxi=pecur
        step=1
      else
        mini=pecur
        maxi=1
        step=-1
      endif
      if(itrsdb(1,ptf).eq.isovaleurs)then ! trace d'isovaleurs 
        do j=1,nbciso(ptf)
          attv(1,j)=tciso(j,ptf)
          attv(2,j)=10  ! epaisseur en 1/100 iem de mm. 
          if(nbcolo.gt.8)then
            attv(3,j)=drwiso(ptf)
          else
            attv(3,j)=mod(j,4)
          endif
          if(filiso(ptf).eq.traits_iso.and.nbcolo.le.8
     +    .or.sviso(ptf).eq.volumes_iso)then
            attv(4,j)=abs(freqiso-mod(j,freqiso/4))  ! init pour affichage des numeros d'isovaleurs
          else
            attv(4,j)=-2  ! init pour non affichage des numeros d'isovaleurs
          endif
        enddo
      endif
      if(affichage.eq.oui)then
        call instxt(outfil,'Affichage des elements')                    #FR
c       call instxt(outfil,'Display of the elements')                   #GB
      elseif(affichage.eq.proximite.or.affichage.eq.designation)then
        call instxt(outfil,'Cherche les elements designes')             #FR
c       call instxt(outfil,'Find designated elements')                  #GB
      endif
      call afftxt(outfil)
      if(affichage.eq.oui)then
        if(surnd(ptf))then
c         affichage des cubes englobants les objets
          ptoc=ptocc(ptf)    ! pointeur sur occurence 
3         continue           ! pour tous les objets de la fenetre 
          if(ptoc.gt.0)then
            pto=ptobj(ptoc)
            sx=extrem(2,1,pto)-extrem(1,1,pto)
            sy=extrem(2,2,pto)-extrem(1,2,pto)
            sz=extrem(2,3,pto)-extrem(1,3,pto)
            dx=extrem(1,1,pto)
            dy=extrem(1,2,pto)
            dz=extrem(1,3,pto)
            call push                ! debut de transformations 
              call scal(sx,sy,sz)
              call trsl(dx,dy,dz)
            call prepar             ! preparation a visualisation 
             if(.not.stere)call ligh3(-1,-1,coltxt)     ! couleur du cube 
             call ccube(ptf,-1)        ! objet cube englobant l'objet 
            call pull               ! fin de transformations 
            ptoc=nxtocc(ptoc)
            goto 3
          endif
        endif
      endif
      do j=mini,maxi,step ! on affiche chaque face
        ptoc=m(apocc+j-1) 
        if(ptoc.lt.0)then ! ELEMENTS COUPES | ISO-VOLUMIQUES 
          ptoc=abs(ptoc)
          nue=1 ! numero de l'element a voir
          nuf=0 ! numero de la face a voir 
          typ=m(anelm+j-1) ! typ de l'element a voir
          typag(3)=m(anfac+j-1)/100   ! decodage du typage 
          typag(2)=(m(anfac+j-1)-100*typag(3))/10
          typag(1)=m(anfac+j-1)-100*typag(3)-10*typag(2)
          nbcsol(3)=m(asncso+j-1)/100   ! decodage du nombre de champs de la solution
          nbcsol(2)=(m(asncso+j-1)-100*nbcsol(3))/10
          nbcsol(1)=m(asncso+j-1)-100*nbcsol(3)-10*nbcsol(2)
          do nbso=1,3
            nbsol(nbso)=1   ! nombre d'elements de la solution
            if(typag(nbso).eq.solu_som)then
              nbsol(nbso)=4    ! nombre d'elements de la solution
            elseif(typag(nbso).eq.solu_elm)then
              nbsol(nbso)=1    ! nombre d'elements de la solution
            endif
          enddo  ! sur nbso
c          print*,'aff_3d:ELEMENTS COUPES | ISO-VOLUMIQUES '
c     +    ,' nue=',nue,' nuf=',nuf,' prov=',m(aprov+j-1)
c     +    ,' qvoir=',qvoir(ptf)
          call thick(0.01)
          couper=elm_section 
          call aff_elm1(ptf,couper,nue,nuf,xm(abary+3*(j-1))
     +    ,xm(ascoor+3*(ptoc-1)),xsom,xvoi,typ
     +    ,xrefs,xrefe,xreff,0,0,xflg
     +    ,xm(assolu1+(ptoc-1))      ! solut1
     +    ,xm(assolu2+3*(ptoc-1))    ! solut2
     +    ,xm(assolu3+9*(ptoc-1))    ! solut3
     +    ,nbcsol,typag,4
     +    ,1,nbsol,attv,m(aprov+j-1),dim,0,m,xm,ptoc)
        else   ! ELEMENT ENTIER 
          pto=ptobj(ptoc)
          nue=m(anelm+j-1) ! numero de l'element a voir
          nuf=m(anfac+j-1) ! numero de la face a voir 
          if(itrsdb(1,ptf).ne.no_interprete.or.
     +       itrsdb(2,ptf).ne.no_interprete.or.
     +       itrsdb(3,ptf).ne.no_interprete)then   ! topo + solution (elm|som)
            do nbso=1,3
              ptso=ptsolu(nbso,ptoc)
              if(ptso.gt.0.and.itrsdb(nbso,ptf).ne.no_interprete)then
                typag(nbso)=typage(ptso)
                if(typag(nbso).eq.solu_som)then    ! solution aux sommets
                  nbcsol(nbso)=nbcobj(ptso)  ! nombre de champs de la solution
                  nbsol(nbso)=nbsobj(ptso)   ! nombre d'elements de la solution
                  solut(nbso)=adsol(ptso)    ! adresse de la solution 
                elseif(typag(nbso).eq.solu_elm)then     ! solution aux elements 
                  nbcsol(nbso)=nbcobj(ptso)  ! nombre de champs de la solution
                  nbsol(nbso)=nbeobj(ptso)   ! nombre d'elements de la solution
                  solut(nbso)=adsol(ptso)    ! adresse de la solution 
                endif
              else
                typag(nbso)=typage(pto)
                nbsol(nbso)=0   ! nombre d'elements de la solution
                nbcsol(nbso)=0  ! nombre de champs de la solution
                solut(nbso)=1   ! adresse de la solution 
              endif
            enddo ! sur nbso
          else     ! topologie  seule
            do nbso=1,3
              typag(nbso)=typage(pto)
              nbsol(nbso)=0   ! nombre d'elements de la solution
              nbcsol(nbso)=0  ! nombre de champs de la solution
              solut(nbso)=1   ! adresse de la solution 
            enddo ! nbso
          endif
          
          pttl=aplcur
          if(pttl.eq.0)then
            pttl=1
          endif
            
          call thick(0.01)
          call aff_elm1(ptf,elm_entier,nue,nuf,xm(abary+3*(j-1))
     +    ,xm(adcoor(pto)),m(adsom(pto)),m(advoi(pto)),m(adtyp(pto))
     +    ,m(adrefs(pto)),m(adrefe(pto)),m(adreff(pto))
     +    ,m(adnume(pto)),m(adnum(pto))
     +    ,m(adflg(pto)),xm(solut(1)),xm(solut(2)),xm(solut(3))
     +    ,nbcsol,typag,nbsobj(pto),nbeobj(pto)
     +    ,nbsol,attv,m(aprov+j-1),dim,m(pttl+j-1),m,xm,ptoc)
        endif
      enddo   ! affichage de chaque faces
                
c      print*,'                 Liberation normale'
      ptoc=ptocc(ptf)    ! pointeur sur occurence 
14    continue        ! pour tous les objets de la fenetre 
      if(ptoc.gt.0)then
        pto=ptobj(ptoc)
        ptso=ptsolu(2,ptoc)
        if(ptso.gt.0)then
          if(ptlcur(ptoc).ne.0)then
c            print*,'liberation de ptlcur(',ptoc,')  ',ptlcur(ptoc)
            call aldydl(m,ptlcur(ptoc))  
          endif
        endif
        ptoc=nxtocc(ptoc)
        goto 14
      endif
      if(i5.gt.0)then
c        print*,'liberation de aplcur ',aplcur
        call aldydl(m,aplcur)  
      endif
c      print*,'liberation de abary ',abary
      call aldydl(m,abary) 
c      print*,'liberation de apocc ',apocc
      call aldydl(m,apocc)  
c      print*,'liberation de anelm ',anelm
      call aldydl(m,anelm)  
c      print*,'liberation de anfac ',anfac
      call aldydl(m,anfac)  
c      print*,'liberation de aprov ',aprov
      call aldydl(m,aprov)  
c      print*,'liberation de ascoor ',ascoor
      call aldydl(m,ascoor)  
c      print*,'liberation de assolu1 ',assolu1
      call aldydl(m,assolu1)  
c      print*,'liberation de assolu2 ',assolu2
      call aldydl(m,assolu2)  
c      print*,'liberation de assolu3 ',assolu3
      call aldydl(m,assolu3)  
c      print*,'liberation de asncso ',asncso
      call aldydl(m,asncso)  
      if(affichage.eq.oui)then
        if(surnd(ptf))then  ! objet cube englobant l'objet 
c         affichage des triedres et des cubes englobants les objets
          ptoc=ptocc(ptf)    ! pointeur sur occurence 
2         continue           ! pour tous les objets de la fenetre 
          if(ptoc.gt.0)then
            pto=ptobj(ptoc)
            sx=extrem(2,1,pto)-extrem(1,1,pto)
            sy=extrem(2,2,pto)-extrem(1,2,pto)
            sz=extrem(2,3,pto)-extrem(1,3,pto)
            dx=extrem(1,1,pto)
            dy=extrem(1,2,pto)
            dz=extrem(1,3,pto)
            call push                ! debut de transformations 
              call scal(sx,sy,sz)
              call trsl(dx,dy,dz)
            call prepar             ! preparation a visualisation 
cx              call draw3(1)          ! trace en traits pointilles
cx              if(.not.stere)call ligh3(-1,-1,coltxt)     ! couleur du triedre 
cx              call triedr            ! objet triedre 
              if(.not.stere)call ligh3(-1,-1,coltxt)     ! couleur du cube 
              call ccube(ptf,1)        ! objet cube englobant l'objet 
            call pull               ! fin de transformations 
            ptoc=nxtocc(ptoc)
            goto 2
          endif
        endif
cx        call draw3(0)          ! trace en traits continus 
        if(itrsdb(2,ptf).eq.vecteur)then
          do i=1,vnblgc(ptf)
            call lgncur2(vlgcur(1,i,ptf),2,ptf,vecteur,.false.)
          enddo
        endif
        if(itrsdb(3,ptf).eq.tenseur)then
          do i=1,tnblgc(ptf)
            call lgncur2(tlgcur(1,i,ptf),2,ptf,tenseur,.false.)
          enddo
        endif
      elseif(affichage.eq.proximite.or.affichage.eq.designation)then
        call ligh3(-1,-1,coltrt(ptf))
        call thick(0.5)
        call mov3to(stkxyz(1,mxsktx),stkxyz(2,mxsktx),stkxyz(3,mxsktx))
        call lin3to(stkxyz(1,mxsktx-1),stkxyz(2,mxsktx-1)
     +                                ,stkxyz(3,mxsktx-1))
        call lin3to(stkxyz(1,mxsktx-2),stkxyz(2,mxsktx-2)
     +                                ,stkxyz(3,mxsktx-2))
        call lin3to(stkxyz(1,mxsktx),stkxyz(2,mxsktx),stkxyz(3,mxsktx))
      endif
      call pull
      return

20000 continue
      call instxt(outfil,'AFF_3D:ERREUR ALLOCATEUR')                    #FR
c     call instxt(outfil,'AFF_3D:ERROR ALLOCATOR')                      #GB
      call afftxt(outfil)
      call dring
      print*,'      AFF_3D:ERREUR ALLOCATEUR:'                          #FR
c     print*,'      AFF_3D:ERROR ALLOCATOR:'                            #GB
      print*,' ptf=',ptf,' ptoc=',ptoc,' lmax=',lmax
      print*,' solut=',solut,' nbcsol=',nbcsol,' nbsol=',nbsol
      print*,' adcoor=',adcoor(pto),' adsom=',adsom(pto)
      print*,' advoi=',advoi(pto),' adtyp=',adtyp(pto)
      print*,' adrefs=',adrefs(pto),' adrefe=',adrefe(pto)
      print*,' adreff=',adreff(pto),' adflg=',adflg(pto)
      print*,' nbsobj=',nbsobj(pto),' nbeobj=',nbeobj(pto)    
      print*,' acrit=',acrit,' abary=',abary,' anfac=',anfac
      print*,' anelm=',anelm,' apocc=',apocc,' aprov=',aprov
      print*,' ascoor=',ascoor, ' asncso=',asncso
      print*,' assolu1=',assolu1,' assolu2=',assolu2
     +         ,' assolu3=',assolu3
30000 continue
c      print*,'30000                LIBERATION TOTALE'
      ptoc=ptocc(ptf)    ! pointeur sur occurence 
13    continue        ! pour tous les objets de la fenetre 
      if(ptoc.gt.0)then
        pto=ptobj(ptoc)
        ptso=ptsolu(2,ptoc)
        if(ptso.gt.0)then
          if(ptlcur(ptoc).ne.0)then
c            print*,'liberation de ptlcur(',ptoc,')  ',ptlcur(ptoc)
            call aldydl(m,ptlcur(ptoc))  
          endif
        endif
        ptoc=nxtocc(ptoc)
        goto 13
      endif
      if(i5.gt.0)then
c        print*,'liberation de aplcur ',aplcur
        call aldydl(m,aplcur)  
      endif
c      print*,'liberation de abary ',abary
      call aldydl(m,abary) 
c      print*,'liberation de apocc ',apocc
      call aldydl(m,apocc)  
c      print*,'liberation de anelm ',anelm
      call aldydl(m,anelm)  
c      print*,'liberation de anfac ',anfac
      call aldydl(m,anfac)  
c      print*,'liberation de aprov ',aprov
      call aldydl(m,aprov)  
c      print*,'liberation de ascoor ',ascoor
      call aldydl(m,ascoor)  
c      print*,'liberation de acrit ',acrit
      call aldydl(m,acrit) 
c      print*,'liberation de assolu1 ',assolu1
      call aldydl(m,assolu1)  
c      print*,'liberation de assolu2 ',assolu2
      call aldydl(m,assolu2)  
c      print*,'liberation de assolu3 ',assolu3
      call aldydl(m,assolu3)  
c      print*,'liberation de asncso ',asncso
      call aldydl(m,asncso)  
cx      call aldyimc(m)
      call pull    ! desempile le graphique 
      end
