      subroutine aff_mdf(ptf,bbeta)
      integer ptf   ! pointeur sur la fenetre 
      real bbeta    ! angle beta de visualisation 3 d 
       include 'td2d.ins'
       include 'bds.ins'
      external aldysz
      integer aldysz
c ======================================================================
      real msq(4),obsph(3)
      integer i,k,ptoc,ptso,pto,nbso
      character*16 typsol(3)
      data typsol/'scalaire','vectorielle','tensorielle'/


      print*,'########## AFF_MDF: fenetre numero:',ptf
     +      ,' --->',(f(i,ptf),i=1,4)
      if(.not.debug)return

      print*,'nbcolo=',nbcolo
      if(dimfen(ptf).eq.3)then
        print*,'VISUALISATION 3D:'
        print*,'   observateur 3d =',(pobs(i,ptf),i=1,3)
        print*,'   point regarde 3d =',(pvu(i,ptf),i=1,3)
        print*,'   alpha            =',alpha(ptf)
        print*,'   beta             =',bbeta 
        print*,'   verticale        =',verti(ptf)
        call carsph(pobs(1,ptf),pvu(1,ptf),obsph,verti(ptf))
        print*,'   longitude =',obsph(1)*180./pi
        print*,'   latitude  =',obsph(2)*180./pi
        print*,'   distance  =',obsph(3)
        print*,'   Zmin      =',masque(5,ptf)
        print*,'   Zmax      =',masque(6,ptf)
      else
        print*,'VISUALISATION 2D:'
        print*,'   masque deformant pour objets 2D='
     +        ,(masque(i,ptf),i=1,4)
        call qmsq(masque(1,ptf),f(1,ptf),msq)
        print*,'   masque non deformant pour objets 2D =',msq
      endif
      print*,'COMMENT_VOIR'
      print*,'    shrink/facette          =',shrink(ptf)
      print*,'    shrink/objet            =',vshrnk(ptf)
      print*,'    coplanarite             =',coplan(ptf)
      print*,'    trace du cube englobant =',surnd(ptf)
      k=1
      do i=1,maxref
        if(filtref(i,ptf).eq.fin)then
          k=i
          goto  2
        endif
      enddo
2     continue
      print*,'    filtre sur references des sous domaines:'
     +                    ,(filtref(i,ptf),i=1,k)

      print*,'    trace traits... =',qvoir(ptf)
      if(qvoir(ptf).eq.faces_vues)then
        print*,'       faces vues'
      elseif(qvoir(ptf).eq.faces_cachees)then
        print*,'       faces cachees'
      elseif(qvoir(ptf).eq.peau_traits)then
        print*,'       peau traits'
      elseif(qvoir(ptf).eq.pas_peau)then
        print*,'       trace pas la peau'
      else
        print*,'       QVOIR non defini',qvoir(ptf),ptf
      endif

      print*,'    type trace traits=',drwtra(ptf)
      if(drwtra(ptf).eq.continue)then
        print*,'       continue'
      elseif(drwtra(ptf).eq.pointille)then
        print*,'       pointille'
      elseif(drwtra(ptf).eq.tirete)then
        print*,'       tirete'
      elseif(drwtra(ptf).eq.mixte)then
        print*,'       mixte'
      elseif(drwtra(ptf).eq.transparent)then
        print*,'       transparent  (non trace)'
      else
        print*,'       DRWTRA non defini',drwtra(ptf),ptf
      endif

      print*,'    couleur remplissage faces=',colfac(ptf)
      print*,'    couleur des aretes       =',coltrt(ptf)
      if(cutbd(ptf).eq.coupe)then
        print*,'       ON COUPE'
        if(dimfen(ptf).eq.3)then
          print*,'       equation du plan de coupe'
     +               ,(planco(i,ptf),i=1,4)
        else
          print*,'       equation de la droite de coupe'
     +               ,(planco(i,ptf),i=1,3)
        endif
        if(modcut(ptf).eq.opaque_cut)then
          print*,'       Coupe opaque'
        elseif(modcut(ptf).eq.transpar_cut)then
          print*,'       Coupe transparente'
        elseif(modcut(ptf).eq.section_cut)then
          print*,'       Section'
        endif
      else
        print*,'       ON NE COUPE PAS'
      endif
      
      do nbso=1,3
        print*,'    L''interpretation de la S.D. associee numero',nbso
     +      ,' est',itrsdb(nbso,ptf)
        if(itrsdb(nbso,ptf).eq.no_interprete)then
          print*,'       no_interprete'
        elseif(itrsdb(nbso,ptf).eq.isovaleurs)then
          print*,'       isovaleurs'
          print*,'       nombre d''isovaleurs=',nbiso(ptf)
          print*,'       valmin=',vmiso(ptf)
          print*,'       valmax=',vmaso(ptf)
          if(filiso(ptf).eq.traits_iso.or.nbcolo.le.8)then
            print*,'       iso au traits'
          else
            print*,'       iso remplies'
          endif
          if(rvbiso(ptf).eq.rvb)then
            print*,'      Interpolation des couleurs sur le RVB'
          elseif(rvbiso(ptf).eq.hsl)then
            print*,'      Interpolation des couleurs sur le HSL'
          endif
          print*,'      Table correspondance valeur , couleur'
          print'(A,T20,20(1P,G11.4,3X))',
     +    'Valeurs:',(valbas(i,ptf),i=1,nbvals(ptf))
          print'(A,T20,20(I3,A,I3,A))',
     +    'Numero couleurs:',
     +    (ncobas(1,i,ptf),' | ',ncobas(2,i,ptf),'     '
     +        ,i=1,nbvals(ptf))
          print'(A,T25,20(4X,1P,F6.3,4X))',
     +    'Raisons:',(raibas(i,ptf),i=1,nbvals(ptf))
          print'(A,T25,20(4X,1P,F6.3,4X))',
     +    'Densite:',(denbas(i,ptf),i=1,nbvals(ptf))
          do i=1,nbbase(ptf)
            print*,'          numero couleur',i,'  rvb='
     +                         ,(colbas(k,i,ptf),k=1,3)
          enddo
          print*,' tables valeurs couleurs:'
          do i=1,nbciso(ptf)
            print*,i,'    valeur=',tviso(i,ptf),' couleur=',tciso(i,ptf)
     +            ,'  r=',r(tciso(i,ptf))
     +            ,'  v=',v(tciso(i,ptf))
     +            ,'  b=',b(tciso(i,ptf))
          enddo
          print*,'    type trace traits des isos=',drwiso(ptf)
          if(drwiso(ptf).eq.continue)then
            print*,'       continue'
          elseif(drwiso(ptf).eq.pointille)then
            print*,'       pointille'
          elseif(drwiso(ptf).eq.tirete)then
            print*,'       tirete'
          elseif(drwiso(ptf).eq.mixte)then
            print*,'       mixte'
          elseif(drwiso(ptf).eq.transparent)then
            print*,'       transparent  (non trace)'
          else
            print*,'       DRWISO non defini',drwiso(ptf),ptf
          endif
        elseif(itrsdb(nbso,ptf).eq.deformee)then
          print*,'       deformee'
        elseif(itrsdb(nbso,ptf).eq.vecteur)then
          print*,'       vecteur'
        elseif(itrsdb(nbso,ptf).eq.tenseur)then
          print*,'       tenseur'
        elseif(itrsdb(nbso,ptf).eq.coupe)then
          print*,'       coupe'
        else
          print*,'       ITRSDB non defini',itrsdb(nbso,ptf),ptf
        endif
      enddo

      print*,'    numero/refs      =',typtra(ptf)
      if(typtra(ptf).eq.aucun)then
        print*,'       aucun numeros de trace'
      elseif(typtra(ptf).eq.references)then
        print*,'       references'
        k=2
      elseif(typtra(ptf).eq.numeros)then
        print*,'       numeros'
        k=1
      else
        print*,'       TYPTRA non defini',typtra(ptf),ptf
      endif

      print*,'    sous dom,noeud,...=',(numtra(i,ptf),i=1,2)
      if(typtra(ptf).ne.aucun)then
        if(numtra(k,ptf).eq.noeuds)then
          print*,'       noeuds'
        elseif(numtra(k,ptf).eq.aretes)then
          print*,'       aretes'
        elseif(numtra(k,ptf).eq.sous_dom)then
          print*,'       sous_dom'
        elseif(numtra(k,ptf).eq.faces)then
          print*,'       Faces'
        elseif(numtra(k,ptf).eq.tout)then
          print*,'       tout'
        elseif(numtra(k,ptf).lt.0)then
         print*,'        le numero particulier:',
     +             abs(numtra(k,ptf))
        else
          print*,'       NUMTRA non defini',numtra(k,ptf)
     +          ,ptf
        endif
      endif
      ptoc=ptocc(ptf)
1     continue
      if(ptoc.gt.0)then
        print*,'                 OBJETS A VOIR:'
        pto=ptobj(ptoc)
        if(pto.gt.0)Then
          print*,'Type de l''objet de topologie: "',typobj(pto),'"'
          print*,'Dimension de l''objet principal:',dimobj(pto)
          print*,'Nom de l''objet principal="'
     +    ,namobj(pto)(1:lnamobj(pto)),'"'
          print*,'Ecombrement : '
          print*,'       xmin=',extrem(1,1,pto),' xmax=',extrem(2,1,pto)
          print*,'       ymin=',extrem(1,2,pto),' ymax=',extrem(2,2,pto)
          print*,'       zmin=',extrem(1,3,pto),' zmax=',extrem(2,3,pto)
          print*,'Nombre d''elements =',nbeobj(pto)
          print*,'Nombre de points =',nbsobj(pto)
          print*,'Adresses dans super-tableau des tableaux:'
          print*,'   des types des elements:',adtyp(pto)
     +             ,'    de longueur=',aldysz(m,adtyp(pto))
          print*,'   des sommets des elements:',adsom(pto)
     +             ,'    de longueur=',aldysz(m,adsom(pto))
          print*,'   des voisins des elements:',advoi(pto)
     +             ,'    de longueur=',aldysz(m,advoi(pto))
          print*,'   des flags des elements tracables:',adflg(pto)
     +             ,'    de longueur=',aldysz(m,adflg(pto))
          print*,'   des originaux des elements:',adorig(pto)
     +             ,'    de longueur=',aldysz(m,adorig(pto))
          print*,'   des numeros originaux des elements:',adnume(pto)
     +             ,'    de longueur=',aldysz(m,adnume(pto))
          print*,'   des numeros de sous-domaines des elements:',
     +           adrefe(pto),'    de longueur=',aldysz(m,adrefe(pto))
          print*,'   des numeros de references des faces et aretes:',
     +           adreff(pto),'    de longueur=',aldysz(m,adreff(pto))
          print*,'   des coordonnees des points:',adcoor(pto)
     +             ,'    de longueur=',aldysz(m,adcoor(pto))
          print*,'   des references des points:',adrefs(pto)
     +             ,'    de longueur=',aldysz(m,adrefs(pto))
          print*,'   des numeros originaux des points:',adnum(pto)
     +             ,'    de longueur=',aldysz(m,adnum(pto))
        endif
        do nbso=1,3
          ptso=ptsolu(nbso,ptoc)
          if(ptso.gt.0)then
            print*,'      SOLUTION de type:',nbso,' : ',typsol(nbso)
            print*,'Type de l''objet solution: "',typobj(ptso),'"'
            print*,'Dimension de l''objet solution:',dimobj(ptso)
            print*,'Nom de l''objet solution="'
     +          ,namobj(ptso)(1:lnamobj(ptso)),'"'
            if(typage(ptso).eq.solu_som)then
              print*,'Solution aux sommets'
              print*,'Nombre de valeurs de la solution :',nbsobj(ptso)
            else
              print*,'Solution aux elements'
              print*,'Nombre de valeurs de la solution :',nbeobj(ptso)
            endif
            print*,'Nombre de champs de la solution :',nbcobj(ptso)
            if(sviso(ptf).eq.volumes_iso)then 
              print*,'Interpretation: ISOVALEUR VOLUMIQUE'
            elseif(sviso(ptf).eq.surfaces_iso)then 
              print*,'Interpretation: ISOVALEUR SURFACIQUE'
            endif 
            print*,
     +    'Adresse dans super-tableau du tableau de la solution'
     +          ,adsol(ptso),'    de longueur=',aldysz(m,adsol(ptso))
          endif
        enddo
        print*,'-------------------------------------------------------'
        ptoc=nxtocc(ptoc)
        goto 1
      endif
      end
