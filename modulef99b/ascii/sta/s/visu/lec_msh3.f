      subroutine lec_msh3(typel,nfic1,nfic2,nfic3,nfic4,nbs,nbe
     + ,nbf_front,na,nf,ns
     + ,typ,som,voi,flg,orig,nume,refe,reff
     + ,coord,refs,num
     + ,count,solut3,solut4,solut5,solut6,status,lirvoi)
      integer typel,nfic1,nfic2,nfic3,nfic4,nbs,nbe,na,nf,ns,nbf_front
      integer typ(nbe),som(4,nbe),voi(4,nbe),flg(nbe)
     +      ,orig(nbe),nume(nbe),refe(nbe)
     +      ,reff(2,nbe),refs(nbs),num(nbs),count(nbs)
      integer status
      logical lirvoi
      real coord(3,nbs),solut3(3,nbe),solut4(3,nbs)
      real solut5(3,3,nbe),solut6(3,3,nbs)
      include 'td2d.ins'
      include 'bds.ins'
c=====================================================================
      external volume4
      real volume4
      integer hcodf
      external hcodf
      integer ff(128),indx,nbss,nbsi,refff(10)
      integer nbs_init,nbbli,icube
      integer nbele,loele,nbelef,loelef
      integer nbpoi,lopoi,nbpoif,lopoif
      integer nbsub,losub,nbsubf,losubf
      integer ideb,ifin
      integer rff,ra(128)
      integer i,j,k,l,ll,i1,i2,dimm
      character*256 buf
      character*256 carte
      real*8 coor8(3)
      integer nue,nuf,h,s,p(3),nbf,nbp,nhcod,hcod,refa,facess,refaa
      integer xnue,xnuf,xp(3),xs,xh,xmi,xma,xpt,arets,ma,mi
      logical creer_sol
      integer nusa(2,6) ! numero des 2 sommets de l'arete
      integer nusf(3,4) ! numero des 3 sommets des 4 faces
      integer nuaf(3,4) ! numero des 3 aretes des 4 faces 
      integer next3(3)
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data nusa/1,2 ,1,3 ,1,4 ,2,3 ,2,4 ,3,4/
      data nuaf/4,5,6, 6,3,2, 1,3,5, 4,2,1/
      data next3/2,3,1/

c     NON TRAITES:  ORIG  FLG
            
      refa=0
      facess=0
      refaa=0
      icube=0  ! decalage 
      status=0
      lirvoi=.false.
      do j=1,nbe
        typ(j)=tetraedre ! tous les elements sont des tetraedres 
        nume(j)=j   ! numero initial de l'element 
        refe(j)=0   ! numero de sous domaines
        do i=1,2
          reff(i,j)=0 ! numero de ref des faces et aretes des elements 
        enddo
        flg(j)=-1   ! flag des aretes et faces tracables dans les elements
        orig(j)=0
      enddo

c      print*,' LECTURE DES TETRAEDRES nbe=',nbe,' ns=',ns
      if(typel.eq.1 .or. typel.eq.3 .or. typel.eq.4) then
c       NOBOITE | NOBOITEB | BOITE
c        print*,'lecture des elements nbe=',nbe
        if(typel.eq.1)then  ! noboite
          read(nfic3,*,err=989,end=990)((som(k,j),k=1,ns),j=1,nbe)
        elseif(typel.eq.4)then  ! boite
          read(nfic3,*,err=989,end=990)((som(k,j),k=1,ns),j=1,nbe)
        elseif(typel.eq.3)then   ! noboiteb
          rewind(nfic3)
          read(nfic3,err=989,end=990) nbe,nbs,nbs_init,icube,nbbli
     +                               ,nbele,loele,nbelef,loelef
     +                               ,nbpoi,lopoi,nbpoif,lopoif
     +                               ,nbsub,losub,nbsubf,losubf
          ideb=1
          ifin=loele/ns
          do i=1,nbele
            read(nfic3,err=989,end=990)((som(k,j),k=1,ns),j=ideb,ifin)
            ideb=ideb+loele/ns
            ifin=ifin+loele/ns
          enddo
          if(nbelef.ne.0)then
            ifin=ideb+loelef/ns-1
            read(nfic3,err=989,end=990)((som(k,j),k=1,ns),j=ideb,ifin)
          endif
        endif
c        print*,'lecture des coordonnees nbs=',nbs
        if(typel.eq.1)then    ! noboite
          read(nfic3,*,err=987,end=988)((coord(k,j),k=1,3),j=1,nbs)
        elseif(typel.eq.4)then    ! boite
          read(nfic3,*,err=987,end=988)((coord(k,j),k=1,3),j=1,nbs)
        elseif(typel.eq.3)then  ! noboiteb
          ideb=1
          ifin=lopoi/3
          do i=1,nbpoi
            read(nfic3,err=987,end=988)((coord(k,j),k=1,3),j=ideb,ifin)
            ideb=ideb+lopoi/3
            ifin=ifin+lopoi/3
          enddo
          if(nbpoif.ne.0)then
            ifin=ideb+lopoif/3-1
            read(nfic3,err=987,end=988)((coord(k,j),k=1,3),j=ideb,ifin)
          endif
        endif
      
        nbsi=0
        if(nfic1.gt.0 )then ! si fichier xxx.points existe 
          read(nfic1,*,err=998,end=999)nbsi ! nombre de POINTS originaux 
c          print*,'lecture du nombre de points originaux nbsi=',nbsi
          write(buf,'(a,i9)')'Nombre de points originaux a lire : ',nbsi
          call instxt(outfil,buf)
          call afftxt(outfil)
          do j=1,nbsi
            read(nfic1,*,err=996,end=997)(coor8(k),k=1,3),refs(j+icube)
c            do k=1,3
c              coord(k,j)=coor8(k+icube)
c            enddo
          enddo
        elseif(nfic4.gt.0 )then ! si fichier xxx.mesh existe 
 1        CONTINUE
          read(nfic4,'(a)',err=979, end=978) carte
          k=longg(carte)
c          print*,'carte I="',carte(1:k),'"'
          if(carte.eq.'Dimension')then
            read(nfic4,*,err=979,end=978) dimm
            if(dimm .ne. 3)then
              write(buf,'(a,i9)')'ERREUR Dimension fausse: ',dimm
              call instxt(outfil,buf)
              call afftxt(outfil)
              close(nfic4)
              nfic4=0
              nbsi=0
              GOTO 3
            endif
            GOTO 1
          elseif(carte.eq.'Vertices')then
            read(nfic4,*,err=979,end=978) nbsi
            write(buf,'(a,i9)')'Nombre de points originaux: ',nbsi
            call instxt(outfil,buf)
            call afftxt(outfil)
            do j=1,nbsi
              read(nfic4,*,err=979,end=978) 
     +                   (coor8(k),k=1,3),refs(j+icube)
c              do k=1,3
c                coord(k,j)=coor8(k+icube)
c              enddo
              num(j)=j    ! numero original du point
            enddo
          else
            GOTO 1
          endif
        endif
 3      CONTINUE
        do j=1,nbsi
          num(j)=j    ! numero original du point
        enddo
        do j=nbsi+1,nbs
          refs(j)=0   ! numero de ref du point 
          num(j)=0    ! numero original du point
        enddo
         
c        print*,'lecture des voisins'
        if(typel.eq.4)then ! boite
          read(nfic3,*,err=985,end=986)((voi(k,j),k=1,ns),j=1,nbe)
          lirvoi=.true.
        else
          lirvoi=.false.
        endif

c        print*,'lecture des numero de sous_domaine'
        if(typel.eq.1)then ! noboite
c         numero de sous-domaine
          read(nfic3,*,err=983,end=984)(refe(j),j=1,nbe)
        elseif(typel.eq.3)then ! noboiteb
c         numero de sous-domaine
          ideb=1
          ifin=losub
          do i=1,nbsub
            read(nfic3,err=970,end=990)(refe(j),j=ideb,ifin)
            ideb=ideb+losub
            ifin=ifin+losub
          enddo
          if(nbsubf.ne.0)then
            ifin=ideb+losubf-1
            read(nfic3,err=970,end=990)(refe(j),j=ideb,ifin)
          endif
        endif

c       lecture des numeros de references des aretes et des faces
c       des tetraedres
        do i=1,nbe
          if(typel.eq.1)then ! noboite
            read(nfic3,*,err=3000,end=3000)(refff(k),k=1,10)
            call cd_reff(reff(1,i),refff)
          elseif(typel.eq.3)then ! noboiteb
            read(nfic3,err=3000,end=3000)(refff(k),k=1,10)
            call cd_reff(reff(1,i),refff)
          endif
        enddo
        goto 3000
986   continue
      buf='WARNING: END OF FILE dans lecture des voisins de noboite'    #FR
c     buf='WARNING: END OF FILE while reading neighbours of noboite'    #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      print*,buf
      call dring
      lirvoi=.false.
      goto 3000

985   continue
      buf='               ERREUR Dans lecture des voisins de  noboite'  #FR
c     buf='               ERREUR While reading neighbours of  noboite'  #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      print*,buf
      call dring
      lirvoi=.false.
      goto 3000
984   continue
      buf='WARNING: END OF FILE dans lecture des sous_doms de noboite'  #FR
c     buf='WARNING: END OF FILE While reading sous_doms of noboite'     #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      print*,buf
      call dring
      goto 3000
983   continue
      buf='               ERREUR Dans lecture des sous_doms de  noboite'#FR
c     buf='               ERREUR  While reading sous_doms of  noboite'  #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      print*,buf
      call dring
      goto 3000
982   continue
      buf='WARNING: END OF FILE dans lecture bidon de noboite'          #FR
c     buf='WARNING: END OF FILE while reading bidon of noboite'         #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      print*,buf
      call dring
      goto 3000
981   continue
      buf='               ERREUR Dans lecture bidon de  noboite'        #FR
c     buf='               ERREUR While reading bidon of  noboite'       #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      print*,buf
      call dring
      goto 3000

3000    continue
        
        if(typel.ne.4.and.nfic2.gt.0)then
          print*,'lecture du nombre de faces'
          read(nfic2,*,err=995,end=994)nbf_front        ! nombre de FACES 
          write(buf,'(a,i9)')
     +             'nombre de faces de peau a lire : ',nbf_front
          call instxt(outfil,buf)
          call afftxt(outfil)
c         tableaux de travail 1
          call aldyalc(m,nbf_front,refa,'lec_msh3 faces  refa')
          call aldyalc(m,3*nbf_front,facess,'lec_msh3  faces facess')
          call aldyalc(m,3*nbf_front,refaa,'lec_msh3  faces refaa')
          do indx=1,nbf_front    ! lecture des faces 
            read(nfic2,*,err=993,end=992)nbss,(ff(k),k=1,abs(nbss))
     +                                ,rff,(ra(k),k=1,abs(nbss))
            do k=1,3
              m(facess+3*(indx-1)+k-1)=ff(k)    ! les 3 sommets de la face
            enddo
            m(refa+indx-1)=rff                  ! ref de la face
            do k=1,3
              m(refaa+3*(indx-1)+k-1)=ra(k)    ! les 3 ref des aretes
            enddo
          enddo
        elseif(typel.ne.4 .and. nfic4.gt.0)then
c          rewind(nfic4)
 4        CONTINUE
          read(nfic4,'(a)',err=979,end=978) carte
          k=longg(carte)
c          print*,'carte II="',carte(1:k),'"'
          if(carte.eq.'Triangles')then
            print*,'lecture du nombre de faces'
            read(nfic4,*,err=979, end=978) nbf_front      ! nombre de FACES
            write(buf,'(a,i9)')
     +             'nombre de faces de peau a lire : ',nbf_front
            call instxt(outfil,buf)
            call afftxt(outfil)
c           tableaux de travail 1
            call aldyalc(m,nbf_front,refa,'lec_msh3 faces  refa')
            call aldyalc(m,3*nbf_front,facess,'lec_msh3  faces facess')
            call aldyalc(m,3*nbf_front,refaa,'lec_msh3  faces refaa')
            do indx=1,nbf_front    ! lecture des faces 
              read(nfic4,*,err=979,end=978) (ff(k),k=1,3),rff
              do k=1,3
                m(facess+3*(indx-1)+k-1)=ff(k)    ! les 3 sommets de la face
              enddo
              m(refa+indx-1)=rff                  ! ref de la face
              do k=1,3
                m(refaa+3*(indx-1)+k-1)=0    ! les 3 ref des aretes
              enddo
            enddo
          else
            GOTO 4
          endif
        endif
        if(nfic1.gt.0)close(nfic1)
        if(nfic2.gt.0)close(nfic2)
        if(nfic3.gt.0)close(nfic3)
        if(nfic4.gt.0)close(nfic4)
        nfic1=0
        nfic2=0
        nfic3=0
        nfic4=0
      elseif(typel.eq.2) then    ! AMDBA3
        read(nfic1,*,err=996,end=997)((coord(k,j),k=1,3),j=1,nbs)
        read(nfic1,*,err=989,end=990)((som(k,j),k=1,ns),j=1,nbe)
        do j=1,nbs
          num(j)=j    ! numero des points originaux
          refs(j)=0   ! numero de ref du point 
        enddo
        if(nbf_front.gt.0) then
c        tableaux de travail 1
         call aldyalc(m,nbf_front,refa,'lec_msh3 amdba3  refa')
         call aldyalc(m,3*nbf_front,facess,'lec_msh3  amdba3 facess')
         call aldyalc(m,3*nbf_front,refaa,'lec_msh3  amdba3 refaa')
c         ref des faces frontieres
          read(nfic1,*,err=2000,end=2000)(m(refa+j-1),j=1,nbf_front)
c         ref aretes faces frontieres
          read(nfic1,*,err=2000,end=2000)(m(facess+j-1),j=1,3*nbf_front)
          close(nfic1)
          do j=1,3*nbf_front
            m(refaa+j-1)=0
          enddo
          nfic1=0
          nfic2=0
          nfic3=0
          nfic4=0
        endif
      else
        call tilt
      endif

        if(nbf_front.gt.0) then
          print*,'RECHERCHE DES',nbf_front
     +             ,' FACES FRONTIERE DANS LES',nbe,' TETRAEDRES'
          ns=4
          nbf=4
          nbp=3
          nhcod=nbe
          hcod=0
          arets=0
          call aldyalc(m,nhcod,hcod,'lec amdba3 hcod faces')       ! hcode 
              if(hcod.le.0)goto 888
          call aldyalc(m,ns*nbe,arets,'lec amdba3 arets faces')
              if(arets.le.0)goto 888
          do i=0,nhcod-1
            m(hcod+i)=-ns
          enddo
          do nue=1,nbe   ! pour touts les elements 
            reff(1,nue)=0
            reff(2,nue)=0
            do nuf=1,nbf    ! pour les  faces 
              do l=1,nbp    ! pour les sommets de la face 
                p(l)=som(nusf(l,nuf),nue) 
              enddo
              h=hcodf(p,nbp,nhcod)
              k=nuf+ns*(nue-1)-1
              m(arets+k-1)=m(hcod+h)
              m(hcod+h)=k
            enddo
          enddo
    
          do nuf=1,nbf_front  ! pour toutes les faces frontieres
            s=0
            do l=1,nbp    ! pour les sommets de la face 
              p(l)=m(facess+3*(nuf-1)+l-1) 
              s=s+p(l)    ! somme des sommets 
            enddo
            h=hcodf(p,nbp,nhcod)   ! hcod de la face
            mi=p(1)
            ma=p(1)
            do l=2,nbp
              mi=min(mi,p(l))   ! min des sommets 
              ma=max(ma,p(l))   ! max des sommets 
            enddo
c           on parcourt le chainage hcod(h) pour rechercher un element
c           ayant une face identique a  p(1:3)
            xpt=m(hcod+h)
    2       continue
            xnue=xpt/ns+1
c           print*,'nue=',nue,' nuf=',nuf,' xpt=',xpt,' xnue=',xnue
            if(xpt.ge.0)then
              xnuf=mod(xpt,ns)+1     ! pour la face xnuf  de l'element xnue
              xs=0
              do l=1,nbp
                xp(l)=som(nusf(l,xnuf),xnue) 
                xs=xs+xp(l)    ! somme des sommets 
              enddo
              xh=hcodf(xp,nbp,nhcod)
              if(xh.eq.h)then
                xmi=xp(1)
                xma=xp(1)
                do l=2,nbp
                  xmi=min(xmi,xp(l))   ! min des sommets 
                  xma=max(xma,xp(l))   ! max des sommets 
                enddo
                if(xs.eq.s.and.xmi.eq.mi.and.xma.eq.ma)then ! on a trouve 
c                 LA FACE NUF EST LA FACE XNUF DU TETRAEDRE XNUE
                  call dc_reff(reff(1,xnue),refff)   ! decode reff
                  refff(6+xnuf)=m(refa+nuf-1) ! affecte la ref de la face
                  do l=1,3
                    ra(l)=m(refaa+3*(nuf-1)+l-1) ! recopie les 3 ref des aretes
                  enddo
c                  print*,'    ra',ra(1),ra(2),ra(3)
                  do l=1,3
                    IF(XP(L) .EQ. P(1))THEN
                      if(   xp(next3(l)).ne.p(2)
     +                  .or.xp(next3(next3(l))).ne.p(3))then   ! face inverse
                        k=ra(1)    
                        ra(1)=ra(2)
                        ra(2)=k
c                        print*,'    inverse ra',ra(1),ra(2),ra(3)
                      endif
                      goto 123
                    else      ! decalage circulaire  de 1
                      k=ra(1)
                      ra(1)=ra(2)
                      ra(2)=ra(3)
                      ra(3)=k
c                      print*,'    decale ra',ra(1),ra(2),ra(3)
                    endif
                  enddo
123               continue
c                 affecte la ref des aretes de la face
                  do l=1,3
                    refff(nuaf(l,xnuf))=ra(l)
                  enddo
                  call cd_reff(reff(1,xnue),refff)   ! code reff
c                  print*,' on affecte refff',refff,' au tetra',xnue,
c     +                     ' face',xnuf ,' xp',xp,' p',p
                else
                  xpt=m(arets+xpt-1)  ! element suivant dans le chainage 
                  goto 2
                endif
              else
                xpt=m(arets+xpt-1)  ! element suivant dans le chainage 
                goto 2
              endif
            else  ! on n'a pas trouve d'element contenant cette face????
              print*,'ON N''A PAS TROUVE D''ELEMENT CONTENANT LA FACE'
     +       ,nuf,' de sommets',(m(facess+4*(nuf-1)+l-1),l=1,3)
            endif
          enddo
          if(hcod.gt.0)call aldydl(m,hcod)
          if(arets.gt.0)call aldydl(m,arets)
          if(refa.gt.0)call aldydl(m,refa)
          if(facess.gt.0)call aldydl(m,facess)
          if(refaa.gt.0)call aldydl(m,refaa)
        endif 


2000  continue
      if(refa.gt.0)call aldydl(m,refa)
      if(facess.gt.0)call aldydl(m,facess)
      if(refaa.gt.0)call aldydl(m,refaa)
      if(nfic1.gt.0)close(nfic1)
      if(nfic2.gt.0)close(nfic2)
      if(nfic3.gt.0)close(nfic3)
      if(nfic4.gt.0)close(nfic4)
      nfic1=0
      nfic2=0
      nfic3=0
      nfic4=0
cx      if(.not.lirvoi)then
cx        lnf=3*(3*nbe+128)
cx        call aldyalc(m,lnf,facess,'lec_msh3 facess') ! tableau de travail
cx        if(facess.le.0)goto 20000
cx        call ct3fac(som,nbe,m(facess),nbf,count,nbs,voi,lnf)
cx        if(nbf.gt.0)then
cx          call ct3nua(voi,4,nbe,m(facess),nbf)
cx        else
cx         call instxt(outfil,'LEC_MSH3:ERREUR: Probleme avec les voisins')
cx         call afftxt(outfil)
cx        endif
cx        call aldydl(m,facess)
cx      endif
      
      creer_sol=.false.
      if(infile.eq.non)then
        creer_sol=.true.
      endif

      CREER_SOL=.FALSE.
CCCC      CREER_SOL=.TRUE.

      if( .not. creer_sol)then
        return
      endif
      print*,'LEC_MSH3:CREATION DE SOLUTIONS POUR TESTER' 

      do i=1,nbs
c        print*,'nbs=',nbs,' i=',i
        do k=1,3
          solut4(k,i)=0.
          do l=1,3
            solut6(k,l,i)=1.
          enddo
        enddo
        count(i)=0
      enddo
      do i=1,nbe   ! pour tous les elements
        do l=1,6   ! pour chaque arete 
          i1=som(nusa(1,l),i)   ! les 2 sommets de l'arete
          i2=som(nusa(2,l),i)
          count(i1)=count(i1)+1
          count(i2)=count(i2)+1
c         creation de la solution associee MS3W  ( vecteur en chaque point )
          do k=1,3
            solut4(k,i1)=solut4(k,i1)+coord(k,i2)-coord(k,i1)
           solut4(k,i2)=solut4(k,i2)+coord(k,i1)-coord(k,i2)
          enddo
c         creation de la solution associee MS3M  ( tenseur en chaque point )
          do k=1,3
            do ll=k,3
              solut6(k,ll,i1)=solut6(k,ll,i1)+coord(k,i2)-coord(k,i1)
              solut6(k,ll,i2)=solut6(k,ll,i2)+coord(k,i1)-coord(k,i2)
              solut6(ll,k,i1)=solut6(k,ll,i1)
              solut6(ll,k,i2)=solut6(k,ll,i2)
            enddo
          enddo
        enddo
      enddo
      do i=1,nbs
        if(count(i).gt.0)then
          do k=1,3
            solut4(k,i)=solut4(k,i)/count(i)
            do l=1,3
              solut6(k,l,i)=solut6(k,l,i)/count(i)
c             pour avoir des valeurs propres de signe opposes
              if(solut6(1,1,i).gt.0.)then
                solut6(3,3,i)=-abs(solut6(3,3,i))
              else
                solut6(3,3,i)= abs(solut6(3,3,i))
              endif
            enddo
          enddo
        endif
      enddo
      do i=1,nbe
        do k=1,3
          solut3(k,i)=0.
          do l=1,3
            solut5(k,l,i)=0.
          enddo
        enddo
        do l=1,4
          do k=1,3
c           creation de la solution associee MS3V
c                 ( vecteur en chaque element )
            solut3(k,i)=solut3(k,i)+solut4(k,som(l,i))
c           creation de la solution associee MS3T
c                  ( tenseur en chaque element )
            do ll=1,3
              solut5(k,ll,i)=solut5(k,ll,i)+solut6(k,ll,som(l,i))
            enddo
          enddo
        enddo
        do k=1,3
          solut3(k,i)=solut3(k,i)/4.   ! moyenne des solution aux points
          do l=1,3
            solut5(k,l,i)=solut5(k,l,i)/4.
          enddo
        enddo
      enddo
      return  

888   continue
      buf='              ERREUR ALLOCATION'                             #FR
c     buf='              ERROR IN ALLOCATION'                           #GB
      goto 10000
999   continue
      buf='              END OF FILE dans lecture du nombre de points'  #FR
c     buf='              END OF FILE while reading the number of points'#GB
      goto 10000
998   continue
      buf='               ERREUR dans lecture du nombre de points'      #FR
c     buf='               ERROR while reading the number of points'     #GB
      goto 10000
997   continue
      buf='               END OF FILE dans lecture des points'          #FR
c     buf='               END OF FILE while reading points'             #GB
      goto 10000
996   continue
      buf='               ERREUR dans lecture des points'               #FR
c     buf='               ERROR while reading points'                   #GB
      goto 10000
995   continue
      buf='               ERREUR dans lecture du nombre de faces'       #FR
c     buf='               ERROR while reading the number of  faces'     #GB
      goto 10000
994   continue
      buf='               END OF FILE dans lecture du nombre de faces'  #FR
c     buf='               END OF FILE while reading the number of faces'#GB
      goto 10000
993   continue
      buf='               ERREUR dans lecture des faces'                #FR
c     buf='               ERROR while reading  faces'                   #GB
      goto 10000
992   continue
      buf='               END OF FILE dans lecture des faces'           #FR
c     buf='               END OF FILE while reading faces'              #GB
      goto 10000
990   continue
      buf='          END OF FILE dans lecture des tetraedres'           #FR
c     buf='          END OF FILE while reading tetraedrons'             #GB
      goto 10000
989   continue
      print*,'  i=',i,' j=',j,' k=',k
      buf='              ERREUR Dans lecture des tetraedres'            #FR
c     buf='              ERROR while reading  tetraedrons'              #GB
      goto 10000
 970  continue
      print*,' j=',j
      buf='              ERREUR Dans lecture des references'            #FR
c     buf='              ERROR while reading  references'               #GB
      goto 10000
988   continue
      if(typel.eq.1)then
        buf='      END OF FILE dans lecture des coordonnees de noboite' #FR
c       buf='      END OF FILE while reading  coordinnates of noboite'  #GB
      else
        buf='      END OF FILE dans lecture des coordonnees de noboiteb'#FR
c       buf='      END OF FILE while reading  coordinnates of noboiteb' #GB
      endif
      goto 10000
987   continue
      if(typel.eq.1)then
        buf='          ERREUR Dans lecture des coordonnees de  noboite' #FR
c       buf='          ERROR while reading  coordinnates of noboite  '  #GB
      else
        buf='          ERREUR Dans lecture des coordonnees de  noboiteb'#FR
c       buf='          ERROR while reading  coordinnates of noboiteb '  #GB
      endif
      goto 10000
 979  continue
      buf='               ERREUR dans lecture de mesh'                  #FR
c     buf='               ERROR while reading  mesh'                    #GB
      goto 10000
 978  continue
      buf='               END OF FILE dans lecture de mesh'             #FR
c     buf='               END OF FILE while reading  mesh'              #GB
      goto 10000

10000 continue
      call instxt(outfil,'LEC_MSH3 A DETECTE UNE ERREUR:')              #FR
c     call instxt(outfil,'LEC_MSH3 DETECT A ERROR:')                    #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      print*,buf
      call dring
      if(nfic1.gt.0)close(nfic1)
      if(nfic2.gt.0)close(nfic2)
      if(nfic3.gt.0)close(nfic3)
      if(nfic4.gt.0)close(nfic4)
c     ---- ERREUR --
      status = 1
      return
c      goto 2000

c20000 continue
c      call instxt(outfil,'LEC_MSH3 A DETECTE UNE ERREUR D''ALLOCATION:')
c      call afftxt(outfil)
c      status=1
      end
