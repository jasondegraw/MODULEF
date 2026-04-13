      subroutine aff_2d(ptf,bbeta) 
      integer ptf  ! pointeur sur la fenetre 
      real bbeta   ! angle beta de visualisation 3 d 
      include 'td2d.ins'
      include 'bds.ins'
      external creer_obj,retirer_obj
      integer creer_obj
      logical retirer_obj
c ======================================================================
      integer i,j,pto,ptoc,ptso,colfnd,coltxt
      integer solut(3),nbsol(3),nbcsol(3),typag(3),dim
      real msq(4)
      integer attv(4,maxiso+maxbas+2)
      integer xpto,xnbe,xnbs,nbso
      character*256 chaine1
      logical boole
      
      dim=dimfen(ptf) ! dimension de l'objet 
c     recherche du nombre maxi de champs des solutions affichables dans la fenetre ptf
      call  colbut(ptecran,colfnd,coltxt)
      call clip(.true.)             ! Clipping 2d                              
c       masque non deformant
      call qmsq(masque(1,ptf),f(1,ptf),msq)
      call masqu2(msq(1),msq(2),msq(3),msq(4))
           
      if(affichage.eq.oui)then
        call thick(0.01)
cx        call draw3(drwtra(ptf))
        if(itrsdb(1,ptf).eq.isovaleurs)then ! trace d'isovaleurs 
cx          if(filiso(ptf).eq.traits_iso.or.nbcolo.le.8)then
cx            call draw3(drwiso(ptf))
cx          endif
          do j=1,nbciso(ptf)
            attv(1,j)=tciso(j,ptf)   ! numero de couleur
            attv(2,j)=10             ! epaisseur en 1/100 iem de mm. 
            if(nbcolo.gt.8)then
              attv(3,j)=drwiso(ptf)
            else
              attv(3,j)=mod(j,4)     ! differents types de traits
            endif
            if(filiso(ptf).eq.traits_iso.and.nbcolo.le.8
     +      .or.sviso(ptf).eq.volumes_iso)then
              attv(4,j)=abs(freqiso-mod(j,freqiso/4))  ! init pour affichage des numeros d'isovaleurs
            else
              attv(4,j)=-2  ! init pour non affichage des numeros d'isovaleurs
            endif
          enddo
        endif
      endif
      ptoc=ptocc(ptf)    ! pointeur sur occurence 
1     continue        ! pour tous les objets de la fenetre 
      if(ptoc.gt.0)then
        pto=ptobj(ptoc)
        if(affichage.eq.generation)then
c         creation du nom de la section
          xpto=creer_obj(namobj(pto)(1:lnamobj(pto))//'.cut',typobj(pto)
     +                  ,topologie,2)
          if(xpto.le.0)then
            call instxt(outfil,
     +       'GENERATION:ERREUR :Tous les noms sont occupes')           #FR
c    +       'GENERATION:ERROR :No more room for the names ')           #GB
            call afftxt(outfil)
            call dring
            affichage=oui
            return
          endif
          extrem(1,3,xpto)=0.
          extrem(2,3,xpto)=1.
          xnbe=nbeobj(pto)  ! borne sup 
          xnbs=2*xnbe     ! car ce seront des segments 
          nbeobj(xpto)=xnbe
          nbsobj(xpto)=xnbs

          call aldyalc(m,xnbe,adtyp(xpto),'aff_2d adtyp')      ! types des elements (tetraedres)
          call aldyalc(m,4*xnbe,adsom(xpto),'aff_2d adsom')    ! sommets des elements 
          advoi(xpto)=1
          call aldyalc(m,xnbe,adflg(xpto),'aff_2d adflg')      ! flag de visibilite des aretes et faces
          adorig(xpto)=1
          adnume(xpto)=1
          adrefe(xpto)=1
          adreff(xpto)=1
          call aldyalc(m,2*xnbs,adcoor(xpto),'aff_2d adcoor') ! coords des points 
          adrefs(xpto)=1
          adnum(xpto)=1

          do i=0,xnbe-1
            m(adflg(xpto)+i)=-1
            m(adtyp(xpto)+i)=segment
          enddo
        else
          xnbe=1
          xnbs=1
          xpto=1
c         shrink / barycentre de chaque objet
          call v_shrink(xm(adcoor(pto)),nbsobj(pto),dimfen(ptf)
     +              ,vshrnk(ptf))
        endif
        do nbso=1,3
          ptso=ptsolu(nbso,ptoc)
          if(ptso.gt.0)then  ! topologie + solution 
            typag(nbso)=typage(ptso)
            if(typage(ptso).eq.solu_som)then    ! solution aux sommets
              nbcsol(nbso)=nbcobj(ptso)      !nombre de champs de la solution
              nbsol(nbso)=nbsobj(ptso)       ! nombre d'elements de la solution
              solut(nbso)=adsol(ptso)        ! adresse de la solution 
            else     ! solution aux elements 
              nbcsol(nbso)=nbcobj(ptso)     !nombre de champs de la solution
              nbsol(nbso)=nbeobj(ptso)      ! nombre d'elements de la solution
              solut(nbso)=adsol(ptso)       ! adresse de la solution 
            endif
          else     ! topologie  seule
            typag(nbso)=topologie
            nbsol(nbso)=1    ! nombre d'elements de la solution
            solut(nbso)=1    ! adresse de la solution 
            nbcsol(nbso)=1   ! nombre de champs de la solution
          endif
        enddo
        if(xpto.eq.1.and.adsom(xpto).eq.0)then
          adsom(xpto)=1
        endif
        if(xpto.eq.1.and.adcoor(xpto).eq.0)then
          adcoor(xpto)=1
        endif
        call aff_elm2(ptf,ptoc
     +      ,xm(adcoor(pto)),m(adsom(pto)),m(advoi(pto)),m(adtyp(pto))
     +      ,m(adrefs(pto)),m(adrefe(pto)),m(adreff(pto))
     +      ,m(adnume(pto)),m(adnum(pto))
     +      ,nbsobj(pto),nbeobj(pto)
     +      ,m(adflg(pto)),xm(solut(1)),xm(solut(2)),xm(solut(3))
     +      ,nbcsol,nbsol,dim,typag,attv
     +      ,xpto,xnbs,xnbe,m(adsom(xpto)),m(adcoor(xpto)),nbso )
c       si affichage des vecteurs
        if(itrsdb(2,ptf).eq.vecteur)then
          if(affichage.eq.oui)then
            if(crivct(ptf))then
              call ptcritic(ptf,m(1),1,1,1,vecteur)     !  affichage des points critiques
            endif
          endif
        endif
        if(itrsdb(3,ptf).eq.tenseur)then
          if(affichage.eq.oui)then
            if(critsr(ptf))then
              call ptcritic(ptf,m(1),1,1,1,tenseur)     !  affichage des points critiques
            endif
          endif
        endif
        if(affichage.eq.generation)then
          nbeobj(xpto)=xnbe
          nbsobj(xpto)=xnbs
          if(xnbe.le.1.or.xnbs.le.1)then                           
              call instxt(outfil,'ERREUR: rien a generer!')             #FR
c             call instxt(outfil,'ERROR: nothing to generate!')         #GB
              call instxt(outfil,
     +            ' IL FAUT L''AFFICHAGE DES ISOVALEURS')               #FR
c    +            ' WE NEED DRAWING OF ISOVALUES')                      #GB
              call afftxt(outfil)
              call dring
              print*,'nbeobj=',xnbe,' nbsobj=',xnbs
              chaine1(1:12)='2,topo,'//typobj(pto)//','
              chaine1(13:)=namobj(pto)(1:lnamobj(pto))//'.cut'
              boole= retirer_obj(chaine1,ptf,xpto,.false.)
          endif
        else
c         shrink / barycentre de chaque objet (transformation inverse)
          call v_ishrink(xm(adcoor(pto)),nbsobj(pto),dimfen(ptf)
     +              ,vshrnk(ptf))
        endif
        ptoc=nxtocc(ptoc)
        goto 1
      endif
      if(affichage.eq.proximite.or.affichage.eq.designation)then  ! on trace la droite
        call ligh3(-1,-1,coltrt(ptf))
        call thick(0.5)  ! materialise la section 
        call mov2to(stkxyz(1,1),stkxyz(2,1))
        call lin2to(stkxyz(1,2),stkxyz(2,2))
        call thick(0.01)
      else
        call thick(0.01)
      endif
      if(affichage.eq.oui)then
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
      endif
      end

