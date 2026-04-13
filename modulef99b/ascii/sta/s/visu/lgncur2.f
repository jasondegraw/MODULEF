      subroutine lgncur2(pp0,nbsens,ptf,trac,graph)
c     trace la ligne de courant passant par p0  en coordonnees de l'objet
c     nbsens= +- 1 dans un sens 
c     nbsens=2 dans les 2 sens
c     trac= vecteur ou tenseur
c     graph true on creer un contexte graphique
c           false on prend le contexte graphique courant 
      integer ptf
      real pp0(3)
      integer nbsens,trac
      logical graph
      include 'td2d.ins'
      include 'bds.ins'
      external inelm
      logical  inelm
c ======================================================================
      real msq(4),dx,dy,bbeta,p0deb(3),p0(3)
      integer k,nue,nuf,nbso,ptoc1,ptoc,ptso,pto,pto1,dim
      integer coul,nuedeb,nufdeb,isi,inue
      integer ptcur,aplcur,anfac,anelm,lmax,maxnbp,typag
      parameter(maxnbp=333)
      real xyz(3,maxnbp)

      p0(1)=pp0(1)
      p0(2)=pp0(2)
      p0(3)=pp0(3)
      print*,'LGNCUR2  depart en ',p0,' text=',text(1:3)
     +    ,' ptf=',ptf,' graph=',graph
      dim=dimfen(ptf)
c      if(dim.eq.3)then
c         call instxt(outfil,'LIGNES DE COURANT 3D UNIQUEMENT SUR PEAU') #FR
cc        call instxt(outfil,'3D STREAM LINES ONLY ON THE SKIN')         #GB
c         call afftxt(outfil)
c      endif
                                  
c     recherche triangle de depart
      nue=0
      if(trac.eq.vecteur)then
        nbso=2   ! solution vectorielle
      elseif(trac.eq.tenseur)then   ! tenseur
        nbso=3
      endif
c     recherche de l'element dans lequel se trouve le point p0  
      ptoc1=ptocc(ptf)      ! pointeur sur occurence 
1     continue              ! pour tous les objets de la fenetre 
      if(ptoc1.gt.0)then
        pto1=ptobj(ptoc1)
        ptso=ptsolu(nbso,ptoc1)
        if(ptso.gt.0)then  ! topologie + solution 
          typag=typage(ptso)
c         nbcobj(ptso)       ! nombre de champs de la solution
c         nbsobj(ptso)       ! nombre d'elements de la solution
c         adsol(ptso)        ! adresse de la solution 
c         y a t'il un triangle contenant le point de depart p0
          if(inelm(p0,nue,nuf,dim,xm(adcoor(pto1))
     +      ,m(adsom(pto1)),m(advoi(pto1)),m(adtyp(pto1))
     +      ,nbsobj(pto1),nbeobj(pto1) ) )
     +    then
            pto=pto1
            ptoc=ptoc1
            goto  100
          endif
        endif
        ptoc1=nxtocc(ptoc1)
        goto 1
      endif
      call instxt(outfil,'PAS TROUVE DE TRIANGLE DE DEPART')            #FR
c     call instxt(outfil,'WE DO NOT FIND A STARTING TRIANGLE')          #GB
      call afftxt(outfil)
      print*,'PAS TROUVE DE TRIANGLE DE DEPART'
      return   ! on n'a rien trouve
100   continue
c      print*,'LE TRIANGLE DE DEPART EST NUE=',NUE,' NUF=',NUF
      inue=nue
      call fentr2(f(1,ptf),f(2,ptf),f(3,ptf),f(4,ptf))
      if(graph)then
        if(dim.eq.2)then
          call qmsq(masque(1,ptf),f(1,ptf),msq)
          call masqu2(msq(1),msq(2),msq(3),msq(4))
          call clip(.true.)             ! Clipping 2d 
        else    ! 3D
          bbeta=atan((f(4,ptf)-f(3,ptf))/(f(2,ptf)-f(1,ptf))
     +                 *tan(alpha(ptf)))
          call clip(.true.)             ! Clipping 2d 
          call clip3(.true.,.true.)     ! Clippings 3d (cotes et profondeur ) 
          if(alpha(ptf).gt.0.)then
            call nopers(.false.)          ! Demande perspective 
            call prspct(alpha(ptf),bbeta) ! Angles de perspectives 
          else ! projection orthogonale 
            call nopers(.true.)          ! Demande pas de perspective 
c           masque non deformant
            call qmsq(masque(1,ptf),f(1,ptf),msq)
            dx=0.5*(msq(2)-msq(1))
            dy=0.5*(msq(4)-msq(3))
            msq(1)=-dx
            msq(2)= dx
            msq(3)=-dy
            msq(4)= dy
            call masqu2(msq(1),msq(2),msq(3),msq(4))
          endif
          call push                           ! Debut de transformation   
            call nrmlst(pobs(1,ptf),pobs(2,ptf),pobs(3,ptf)
     +            ,pvu(1,ptf), pvu(2,ptf), pvu(3,ptf),verti(ptf))
          call prepar                   ! Preparation a la visualisation   
        endif
      endif
      call draw3(drwtra(ptf))
c     trace de la ligne de courant
      ptso=ptsolu(nbso,ptoc)
      ptcur=ptlcur(ptoc)
      if(ptcur.eq.0)then  !  si on detruit ptlcur(ptoc)
        ptcur=1
      endif
      if(trac.eq.vecteur)then
        if(stere)then
          call setcol(1.,1.,1.)   
        else
          call setcol(0.,0.8,0.)   ! vert
        endif
        call inqnco(coul)
        coul=-1  ! ne pas changer de couleur
        call drwlcur2(p0,nue,nuf,ptf,ptoc,pto,dim,nbsens
     +      ,xm(adcoor(pto)),m(adsom(pto)),m(advoi(pto)),m(adtyp(pto))
     +      ,m(adrefe(pto))
     +      ,nbsobj(pto),nbeobj(pto)
     +      ,xm(adsol(ptso)),nbcobj(ptso),nbsobj(ptso)
     +      ,xm(adsol(ptso)),nbeobj(ptso)
     +      ,coul,.false.,m,xm
     +      ,m(ptcur),aplcur,anfac,anelm,lmax,.false.,maxnbp,xyz
     +      ,coflgv(ptf)*(10.**echlgv(ptf)),trac,1,typag)
        if(qvoir(ptf).eq.peau_traits)then
          p0(1)=pp0(1)
          p0(2)=pp0(2)
          p0(3)=pp0(3)
          nue=inue
          call setcol(1.,0.,1.)   ! magenta
          call drwlcur3(p0,nue,ptf,ptoc,pto,dim,nbsens
     +      ,xm(adcoor(pto)),m(adsom(pto)),m(advoi(pto)),m(adtyp(pto))
     +      ,m(adrefe(pto))
     +      ,nbsobj(pto),nbeobj(pto)
     +      ,xm(adsol(ptso)),nbcobj(ptso),nbsobj(ptso)
     +      ,xm(adsol(ptso)),nbeobj(ptso)
     +      ,coul,m,xm,m(ptcur),aplcur,anfac,anelm,lmax,maxnbp,xyz
     +      ,coflgv(ptf)*(10.**echlgv(ptf)),typag )
        endif
      elseif(trac.eq.tenseur)then   ! tenseur
c       on trace les directions propres  magenta, cyan, jaune
        nuedeb=nue
        nufdeb=nuf
        do k=1,dim
          p0deb(k)=p0(k)
        enddo

c       trace du tenseur en p0 de nue la ou l'on a clique
        call drwtens(p0,nue,nuf,ptf,dim
     +      ,xm(adcoor(pto)),m(adsom(pto))
     +      ,nbsobj(pto),nbeobj(pto)
     +      ,xm(adsol(ptso)),nbcobj(ptso),nbsobj(ptso)
     +      ,xm(adsol(ptso)),nbeobj(ptso),typag)

        do isi=1,dim   ! pour les directions des vecteurs propres
          if(isi.eq.1)then
            call setcol(1.,0.,1.)   ! magenta
          elseif(isi.eq.2)then
            call setcol(0.,1.,1.)   ! cyan
          else
            call setcol(1.,0.8,0.)   ! jaune
          endif
          if(stere)then
            call setcol(1.,1.,1.)
          endif
          call inqnco(coul)
          if(nbcolo.le.8)then
            call draw3(2)
          endif
          nue=nuedeb
          nuf=nufdeb
          do k=1,dim
            p0(k)=p0deb(k)
          enddo
          call drwlcur2(p0,nue,nuf,ptf,ptoc,pto,dim,nbsens
     +      ,xm(adcoor(pto)),m(adsom(pto)),m(advoi(pto)),m(adtyp(pto))
     +      ,m(adrefe(pto))
     +      ,nbsobj(pto),nbeobj(pto)
     +      ,xm(adsol(ptso)),nbcobj(ptso),nbsobj(ptso)
     +      ,xm(adsol(ptso)),nbeobj(ptso)
     +      ,coul,.false.,m,xm
     +      ,m(ptcur),aplcur,anfac,anelm,lmax,.false.,maxnbp,xyz
     +      ,coflgt(ptf)*(10.**echlgt(ptf)),trac,isi,typag)
        enddo
      endif
      if(dim.eq.3.and.graph)then
        call pull
      endif
      call thick(0.01)
      end

