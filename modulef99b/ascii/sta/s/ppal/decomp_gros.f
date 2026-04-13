      program decomp
      include 'decomp_gros.ins'
      integer longg
      character*80 kinfo
      external longg
      external kinfo
c

      integer points,nbp
cx      integer xx,yy,refxx,hull,work4,work2
      integer nbelm,maxiter
c         
      double precision mat(3,3),vct(3,3),val(3),g(3)
      integer pds

      integer i,j,l,iii,paro(10),pari(10),idev,nusd,status
      real xxx,xmin,xmax,ymin,ymax,errequ,coefs(2,3)
      integer nma,nmi,nmoy
      character*80 string
      character*80 buf
      character*16 buftyp
      integer     lbuftyp
      character*80 buf1
      character*80 date
      character*80 heure
      integer lbuf,nuclu,flag,adr,count
cx      integer cluster_old,nbelm_old
      integer nbessais,stcnx
      logical bool,bool1,bool2,debug,graph,wsolu,pbnuees
      integer wnopo
      integer poids
      integer clu_vois,nbclu_vois
      integer maxloop   ! max iters sur connexification et nuees
      parameter(maxloop=5)
c
c      
      call espion('DECOMP')
      call initis(m,1000,0,0) ! init de bd pour modulef   pour les iinfo
      call aldyin(m,lm)     ! init allocateur Hecht 
c      call exec('ls /tmp/fadi/*fmt > tyty')
c      call exec('ls $HOME/tools/*fmt > tyty')
c      call exec('ls $HOME/emc2_old/*fmt >> tyty')
c      call exec('ls /tmp/fadi/*.nopo > tyty')
c      call exec('ls $HOME/tools/*.nopo > tyty')
c      call exec('ls $HOME/msh3/*.nopo >> tyty')
c      call exec('ls /tmp/fadi/*fmt >> tyty')
      iii=0
cx      open(10,file='tyty')
      nbcluster=24
      lbuftyp=4
      buftyp='nopo'
      lbuf=19
      buf='visu/roue_usee.nopo'
      errequ=0.05
3     continue
      print*,'Nombre maximum de points permis=',mxpts                   #FR
c     print*,'Maximum number of points allowed=',mxpts                  #GB
      print*,'========================================================='
      call rintg('DECOMP :NOMBRE DE CLUSTERS?  SI 0 STOP'               #FR
C     call rintg('DECOMP :NUMBER OF CLUSTERS?  IF 0 STOP'               #GB
     +            ,nbcluster,0,mxcluster)
      print*,'NOMBRE DE CLUSTER CHOISI=',nbcluster                      #FR
C     print*,'NUMBER OF CLUSTER CHOOSEN=',nbcluster                     #GB
      if(nbcluster.eq.0)then
        stop 'decomp'
      endif
      call wchars('Type du fichier d''entre:')                          #FR
C     call wchars('Input file type:')                                   #GB
      call rchars(' nopo | msh2 | am_fmt | amdba | msh3 | amdba3 ?'
     +          ,buftyp,lbuftyp)
      if(lbuftyp.le.0)goto 999
      print*,'========================================================='
      if(buftyp(1:4).eq.'nopo')then
        call rchars('Nom du Fichier nopo d''entre?',buf,lbuf)           #FR
C       call rchars('Name of the nopo input file?',buf,lbuf)            #GB
cx      read(10,'(a)',end=999,err=999)buf
        if(lbuf.le.0)goto 999
        call lire_nopo1(buf(1:lbuf),nbs,nbe,dim,coor,som,vois,typ
     +      ,refs,refe,reff,status)
        if(status.ne.0)goto 999   
      elseif(buftyp(1:4).eq.'msh2')then
        call rchars('Nom du Fichier msh2 d''entre?',buf,lbuf)           #FR
C       call rchars('Name of the msh2 input file?',buf,lbuf)            #GB
        if(lbuf.le.0)goto 999
        call lire_msh22(buf(1:lbuf),nbs,nbe,dim,coor,som,vois,typ
     +      ,refs,refe,reff,status)
        if(status.ne.0)goto 999   
      elseif(buftyp(1:6).eq.'am_fmt')then
        call rchars('Nom du Fichier am_fmt d''entre?',buf,lbuf)         #FR
C       call rchars('Name of the am_fmt input file?',buf,lbuf)          #GB
        if(lbuf.le.0)goto 999
        call lire_fmt(buf(1:lbuf),nbs,nbe,dim,coor,som,vois,typ
     +           ,refs,refe,reff,status)
        if(status.ne.0)goto 999   
      elseif(buftyp(1:6).eq.'amdba3')then
        call rchars('Nom du Fichier amdba3 d''entre?',buf,lbuf)         #FR
C       call rchars('Name of the amdba3 input file?',buf,lbuf)          #GB
        if(lbuf.le.0)goto 999
        call lire_amdba3(buf(1:lbuf),nbs,nbe,dim,coor,som,vois,typ
     +           ,refs,refe,reff,status)
        if(status.ne.0)goto 999   
      elseif(buftyp(1:5).eq.'amdba')then
        call rchars('Nom du Fichier amdba d''entre?',buf,lbuf)          #FR
C       call rchars('Name of the amdba input file?',buf,lbuf)           #GB
        if(lbuf.le.0)goto 999
        call lire_amdba(buf(1:lbuf),nbs,nbe,dim,coor,som,vois,typ
     +           ,refs,refe,reff,status)
        if(status.ne.0)goto 999   
      elseif(buftyp(1:4).eq.'msh3')then
        call rchars('Nom du Fichier msh2 d''entre?',buf,lbuf)           #FR
C       call rchars('Name of the msh2 input file?',buf,lbuf)            #GB
        if(lbuf.le.0)goto 999
        call lire_msh33(buf(1:lbuf),nbs,nbe,dim,coor,som,vois,typ
     +           ,refs,refe,reff,status)
        if(status.ne.0)goto 999   
      else
        goto 3
      endif
       

cx      call carree(dim,nbs,xm(coor),coefs,nbcluster)


      call aldyalc(m,nbs,nu_inits,' nu_inits')      
        if(nu_inits.le.0)then
          nbs=0
          nbe=0
          status=1
          goto 3
        endif
      call aldyalc(m,nbe,nu_inite,' nu_inite')      
        if(nu_inite.le.0)then
          nbs=0
          nbe=0
          status=1
          goto 3
        endif
      do i=1,nbs    ! init des numeros initiaux des sommets
        m(nu_inits+i-1)=i
      enddo
      do i=1,nbe     ! init des numeros initiaux des elements
        m(nu_inite+i-1)=i
      enddo

          
      print*,'========================================================='
      wnopo=0           
      call rintg('ECRIRE:  NOPO=0, SD INTERNE=1, FLS=3, LES TROIS=2'    #FR
C     call rintg('WRITE: NOPO=0, INTERNAL STRUCTURE=1, FLS=3, ALL=2'    #GB
     +           ,wnopo,0,3)
      if(wnopo.eq.0)then
        print*,'On ecrira les ',nbcluster,' nopo'                       #FR
C       print*,'We shall write ',nbcluster,' nopo'                      #GB
      elseif(wnopo.eq.1)then
        print*,'On ecrira la S.D. interne'                              #FR
C       print*,'We shall write the internal data structure'             #GB
      elseif(wnopo.eq.3)then
        print*,'On ecrira les',nbcluster,' structures FLS et la .glob'  #FR
C       print*,'We shall write',nbcluster,' FLS structures and a .glob' #GB
      elseif(wnopo.eq.2)then
        print*,'On ecrira les ',nbcluster,' nopo et la S.D. interne'    #FR
C       print*,'We shall write ',nbcluster,' nopo and internal D.S.'    #GB
      endif

      print*,'========================================================='
      i=1
      print*,'ECRIRE LES FICHIERS POUR GERER DES SOLUTIONS ASSOCIEES?'  #FR
C     print*,'WRITE FILES TO MANAGE ASSOCIATED SOLUTIONS?'              #GB
      print*,'   Numeros des sommets et des elements'                   #FR
C     print*,'   elements and vertex numbers'                           #GB
      print*,'   dans la S.D. initiale'                                 #FR
C     print*,'   in the initial D.S.'                                   #GB
      call rintg(' 0=ECRITURE DES FICHIERS',i,0,1)                      #FR
C     call rintg(' 0=WRITE FILES',i,0,1)                                #GB
      wsolu=i.eq.0
      if(wsolu)then
        print*,'On ecrira les ',nbcluster                               #FR
C       print*,'We shall write ',nbcluster                              #GB
     +        ,' fichiers pour solutions associees'                     #FR
C    +        ,' files for the associated solutions'                    #GB
      else
        print*,'On n''ecrira pas de fichiers pour solutions associees'  #FR
C       print*,'We shall NOT write files for the associated solutions'  #GB
      endif


      print*,'========================================================='
      errequ=errequ*100.
      call rreal(' % MAXI D''ERREUR SUR EQUILIBRAGE?',errequ,0.,95.)    #FR
C     call rreal(' % MAXIMUM ERROR ON BALANCING',errequ,0.,95.)         #GB
      errequ=errequ/100.
      print*,'Max d''erreur sur equilibrage=',errequ*100.,' %'          #FR
C     print*,'Maximum error on balancing=',errequ*100.,' %'             #GB
      debug=.false.
      if(dim.eq.2)then
        print*,'======================================================='
        i=1
        call rintg(' GRAPHIQUE 1= OUI',i,0,1)                           #FR
C       call rintg(' GRAPHICAL OUTPUTS 1= YES',i,0,1)                   #GB
        graph=i.eq.1
        i=0
        print*,'======================================================='
        call rintg('DEBUG GRAPHIQUE 1= OUI',i,0,1)                      #FR
C       call rintg('GRAPHICAL DEBUG 1= YES',i,0,1)                      #GB
        debug=i.eq.1
        idev=0
        if(graph)call defdev(idev,paro,pari,string)
        if(debug)then
          print*,' DEBUG graphique'
        endif
      endif
      
      call clean
cxc     on met l'objet en position standart:
cxc        calcul de la matrice d'inertie et du barycentre
cx      call aldyalc(m,nbs,pds,'pds: poids pour inertie') ! tableau des poids pour inertie
cx      do i=1,nbs
cx        xm(pds+i-1)=1.
cx      enddo
cx      call inertie_mat(dim,xm(coor),xm(pds),nbs,mat,vct,val,g)
cxc         on met l'objet dans le repere des axes d'inertie
cx      call transformation(dim,xm(coor),nbs,vct,g)

c     calcul du nombre sdm_nbclu de clusters pour les sous domains
      call cutsdm(dim,nbs,nbe,xm(coor),m(som),m(vois),m(typ)
     +      ,m(refe),m(refs),m(reff),m(nu_inits),m(nu_inite)
     +      ,nbsdm,sdm_nbs,sdm_nbe,sdm_coor,sdm_som,sdm_vois,sdm_typ
     +      ,sdm_refs,sdm_refe,sdm_reff,sdm_nu
     +      ,sdm_nu_inite,sdm_nu_inits)
      if(nbsdm.gt.nbcluster)then
        print*,'TROP DE SOUS_DOMAINES >',nbcluster
        print*,'sdm_nu=',(sdm_nu(j),j=1,nbsdm)
        stop
      endif
      call qnunbclu(nbsdm,nbcluster,sdm_nbe,sdm_nbclu)

c     boucle pour tous les sdm
      nuclu=1      ! numero du premier cluster du sdm
      do nusd=1,nbsdm  ! pour tous les sous domains
        nbp=sdm_nbe(nusd)  ! nombre d'elements a traiter
        call aldyalc(m,dim*nbp,points,'points pour nuees') ! tableau des points pour nuees
        call aldyalc(m,nbp,poids,'poids pour nuees') ! tableau des poids pour nuees
        print*,' nombre de clusters pour le sous domain numero'         #FR
C       print*,' number of clusters for the sous domain number'         #GB
     +            ,nusd,' de ref',sdm_nu(nusd),' =',sdm_nbclu(nusd)     #FR
C    +            ,nusd,' with ref',sdm_nu(nusd),' =',sdm_nbclu(nusd)   #GB

c       on cree point (bary des elements) pour les nuees
        call initct(sdm_nbs(nusd),sdm_nbe(nusd),dim
     +         ,xm(sdm_coor(nusd)),m(sdm_som(nusd)),m(sdm_vois(nusd))
     +         ,m(sdm_typ(nusd)),m(sdm_refe(nusd)),m(sdm_refs(nusd))
     +         ,nbp,xm(points),xm(poids))

        call aldyalc(m,nbp,cluster,'cluster')              ! tableau des chainage selon le cluster
        call aldyalc(m,dim*sdm_nbclu(nusd),bary,'bary') ! barycentres des clusters
        call aldyalc(m,sdm_nbclu(nusd),nbelm,'nbelm')    ! nombre d'elements par cluster

c       grande loop 4
        nbessais=0
4       continue    ! grande BOUCLE
        nbessais=nbessais+1
        if(nbessais.eq.1)then
          print*,'BLOCS ',nbp
cx          call bblocs1(xm(points),nbp,dim,xm(bary)
cx     +       ,m(nbelm),sdm_nbclu(nusd),m(cluster),xm(poids))
          call aldyalc(m,nbp,pds,'pds: poids pour inertie') ! tableau des poids pour inertie
          do i=1,nbp
            xm(pds+i-1)=1.
          enddo
          call bblocs2(xm(points),nbp,dim,xm(bary)
     +       ,m(nbelm),sdm_nbclu(nusd),m(cluster),xm(pds))
          call aldydl(m,pds)
          if(debug)then
            call draw_mesh(dim,sdm_nbs(nusd),sdm_nbe(nusd)
     +        ,xm(sdm_coor(nusd)),m(sdm_som(nusd)),m(sdm_vois(nusd))
     +        ,m(sdm_typ(nusd)),m(cluster))
            call ppause
          endif
        endif

cx        goto 12345

        i=0
cx        call rintg('Appliquer les NUEES? 0=oui',i,0,1)
        pbnuees=.false.
        if(i.eq.0)then
            maxiter=2*nbessais*mxiter/maxloop
            print*,'NUEES nbp=',nbp,' nbessais=',nbessais
           call aldyalc(m,sdm_nbclu(nusd)**2,clu_vois,'cluster voisins')   ! cluster voisins des cluster
           call aldyalc(m,sdm_nbclu(nusd),nbclu_vois
     +              ,'nombre cluster voisins')    ! nombre de clusters voisins des cluster
           call nnuees1(xm(points),nbp,dim,xm(bary)
     +   ,m(nbelm),sdm_nbclu(nusd),m(cluster),xm(poids)
     +   ,m(clu_vois),m(nbclu_vois),m(sdm_som(nusd)),m(sdm_vois(nusd))
     +   ,m(sdm_typ(nusd)),nbessais,maxiter,pbnuees)
            call aldydl(m,clu_vois)
            call aldydl(m,nbclu_vois)
        endif
                                
cx        if(dim.eq.2)then
cx          call aldyal(m,nbp,cluster_old)         ! tableau des chainage selon le cluster
cx          call aldyal(m,sdm_nbclu(nusd),nbelm_old)    ! nombre d'elements par cluster
cx          do j=1,nbp
cx            m(cluster_old+j-1)=m(cluster+j-1)    ! on sauve pour hull
cx          enddo
cx          do j=1,sdm_nbclu(nusd)
cx            m(nbelm_old+j-1)=m(nbelm+j-1)
cx          enddo
cx        endif

ccxx        if(choix.eq.sommet)then
ccxxc         on met cluster a jour pour les elements 
ccxx          call resolv(sdm_nbs(nusd),sdm_nbe(nusd),dim,xm(sdm_coor(nusd))
ccxx     +         ,m(sdm_som(nusd))
ccxx     +         ,m(sdm_vois(nusd)),m(sdm_refe(nusd)),m(sdm_refs(nusd))
ccxx     +         ,cluster,m(nbelm),sdm_nbclu(nusd))
ccxx        endif
        if(.not.pbnuees)then
c       modifie nbelm et cluster pour RENDRE CONVEX 
        call mk_cvx(sdm_nbe(nusd),sdm_nbs(nusd),dim
     +      ,m(sdm_som(nusd)),m(sdm_vois(nusd)),m(sdm_typ(nusd))
     +      ,xm(sdm_coor(nusd)),m(cluster),m(nbelm),sdm_nbclu(nusd),iii
     +      ,errequ)
        endif

c       modifie nbelm et cluster pour RENDRE CONNEXE 
        bool=.false.
        call aldyalc(m,nbe,flag,'flag1')
        call aldyalc(m,nbe,adr,'adr1')
        call aldyalc(m,nbe,count,'count')
        call mk_cnx(sdm_nbe(nusd),dim
     +      ,m(sdm_vois(nusd)),m(sdm_typ(nusd)),m(cluster),m(nbelm)
     +      ,bool,sdm_nbclu(nusd),m(flag),m(adr),m(count),stcnx
     +      ,errequ)
        call aldydl(m,flag)
        call aldydl(m,adr)
        call aldydl(m,count)

        if(debug)then
          call draw_mesh(dim,sdm_nbs(nusd),sdm_nbe(nusd)
     +    ,xm(sdm_coor(nusd)),m(sdm_som(nusd)),m(sdm_vois(nusd))
     +    ,m(sdm_typ(nusd)),m(cluster))
        endif
                                     
        if(nbessais.gt.1.)then
c         modifie nbelm et cluster pour EQUILIBRER
          call qnubary(xm(points),nbp,dim,xm(bary),xm(poids)
     +           ,m(nbelm),sdm_nbclu(nusd),m(cluster))
          maxiter=2*nbessais*mxiter/maxloop
          call equilibre(sdm_nbe(nusd),sdm_nbs(nusd),dim
     +     ,m(sdm_som(nusd)),m(sdm_vois(nusd)),m(sdm_typ(nusd))
     +     ,xm(sdm_coor(nusd)),m(cluster)
     +     ,m(nbelm),sdm_nbclu(nusd),xm(bary),xm(points),xm(poids)
     +     ,maxiter,bool2,debug,errequ)
        endif
        call qnubary(xm(points),nbp,dim,xm(bary),xm(poids)
     +           ,m(nbelm),sdm_nbclu(nusd),m(cluster))
         
        if(.not.pbnuees)then
c       modifie nbelm et cluster pour RENDRE CONVEX 
        call mk_cvx(sdm_nbe(nusd),sdm_nbs(nusd),dim
     +      ,m(sdm_som(nusd)),m(sdm_vois(nusd)),m(sdm_typ(nusd))
     +      ,xm(sdm_coor(nusd)),m(cluster),m(nbelm),sdm_nbclu(nusd),iii
     +      ,errequ)
        endif

c       modifie nbelm et cluster pour RENDRE CONNEXE 
        bool1=.false.
        call aldyalc(m,nbe,flag,'flag2')
        call aldyalc(m,nbe,adr,'adr2')
        call aldyalc(m,nbe,count,'count')
        call mk_cnx(sdm_nbe(nusd),dim
     +      ,m(sdm_vois(nusd)),m(sdm_typ(nusd)),m(cluster),m(nbelm)
     +      ,bool1,sdm_nbclu(nusd),m(flag),m(adr),m(count),stcnx
     +      ,errequ)
        call aldydl(m,flag)
        call aldydl(m,adr)
        call aldydl(m,count)

cx          if(dim.eq.2)then
cx            do j=1,nbp
cx              m(cluster_old+j-1)=m(cluster+j-1)    ! on sauve pour hull
cx            enddo
cx            do j=1,sdm_nbclu(nusd)
cx              m(nbelm_old+j-1)=m(nbelm+j-1)
cx            enddo
cx          endif
          call qnubary(xm(points),nbp,dim,xm(bary),xm(poids)
     +            ,m(nbelm),sdm_nbclu(nusd),m(cluster))
          if(bool.or.bool1.or.bool2.or.nbessais.le.1)then
            if(nbessais.lt.maxloop)then
cx              if(dim.eq.2)then
cx                call aldydl(m,cluster_old)
cx                call aldydl(m,nbelm_old)
cx              endif
              goto  4
            endif
          endif
           
        if(.not.pbnuees)then
c       modifie nbelm et cluster pour RENDRE CONVEX 
        call mk_cvx(sdm_nbe(nusd),sdm_nbs(nusd),dim
     +      ,m(sdm_som(nusd)),m(sdm_vois(nusd)),m(sdm_typ(nusd))
     +      ,xm(sdm_coor(nusd)),m(cluster),m(nbelm),sdm_nbclu(nusd),iii
     +      ,errequ)
        endif
c       modifie nbelm et cluster pour RENDRE CONNEXE 
        call aldyalc(m,nbe,flag,'flag3')
        call aldyalc(m,nbe,adr,'adr3')
        call aldyalc(m,nbe,count,'count3')
        call mk_cnx(sdm_nbe(nusd),dim
     +      ,m(sdm_vois(nusd)),m(sdm_typ(nusd)),m(cluster),m(nbelm)
     +      ,bool1,sdm_nbclu(nusd),m(flag),m(adr),m(count),stcnx
     +      ,errequ)
        call aldydl(m,flag)
        call aldydl(m,adr)
        call aldydl(m,count)

        if(stcnx.ne.0)goto 4

12345   continue
cx        call de_carree(dim,nbs,xm(sdm_coor(nusd)),coefs) ! on reprend les coordonnees initiales

        call qualite(sdm_nbe(nusd),sdm_nbs(nusd),dim
     +     ,xm(sdm_coor(nusd)),m(sdm_som(nusd)),m(sdm_vois(nusd))
     +    ,m(sdm_typ(nusd)),m(cluster),sdm_nbclu(nusd),m(nbelm))

cxc       ON REMET L'OBJET DANS LE REPERE INITIAL
cx        call inv_transformation
cx     +           (dim,xm(sdm_coor(nusd)),sdm_nbs(nusd),vct,g)

        if(dim.eq.2.and.graph)then
          call draw_mesh(dim,sdm_nbs(nusd),sdm_nbe(nusd)
     +     ,xm(sdm_coor(nusd)),m(sdm_som(nusd)),m(sdm_vois(nusd))
     +     ,m(sdm_typ(nusd)),m(cluster))
cx          call aldyal(m,nbp,hull)          ! tableau de travail pour hull 
cx          call aldyal(m,nbp,xx)            ! tableau de travail 
cx          call aldyal(m,nbp,yy)            ! tableau de travail 
cx          call aldyal(m,sdm_nbclu(nusd),work4)   ! tableau de travail 1 
cx          call aldyal(m,sdm_nbclu(nusd),work2)   ! tableau de travail 1 
cx          call drawhull(xm(xx),xm(yy),m(hull)
cx     +    ,xm(points),dim
cx     +    ,m(cluster_old),nbp,m(work2),m(nbelm_old),m(work4)
cx     +    ,sdm_nbclu(nusd) )
cx          call aldydl(m,hull)
cx          call aldydl(m,xx)
cx          call aldydl(m,yy)
cx          call aldydl(m,work4)
cx          call aldydl(m,work2)
cx          call aldydl(m,cluster_old)
cx          call aldydl(m,nbelm_old)
        endif
        
        if(wnopo.eq.0.or.wnopo.eq.2)then
          call ecrire_nopo(buf(1:lbuf),sdm_nbe(nusd),sdm_nbs(nusd),dim
     +     ,xm(sdm_coor(nusd)),m(sdm_som(nusd)),m(sdm_typ(nusd))
     +    ,m(cluster),m(nbelm),m(sdm_refe(nusd)),m(sdm_refs(nusd))
     +    ,m(sdm_reff(nusd)),sdm_nbclu(nusd),nuclu
     +    ,wsolu,m(sdm_nu_inits(nusd)),m(sdm_nu_inite(nusd)) )
        endif
        if(wnopo.eq.1.or.wnopo.eq.2)then
          call aldyalc(m,sdm_nbclu(nusd)**2,clu_vois,'cluster voisin')   ! cluster voisins des cluster
          call aldyalc(m,sdm_nbclu(nusd),nbclu_vois,'nb cluster voisin')    ! nombre de clusters voisins des cluster
          call ecrire_sd(buf(1:lbuf),sdm_nbe(nusd),sdm_nbs(nusd),dim
     +    ,xm(sdm_coor(nusd)),m(sdm_som(nusd)),m(sdm_vois(nusd))
     +    ,m(sdm_typ(nusd)),m(cluster),sdm_nbclu(nusd),m(sdm_refe(nusd))
     +    ,m(sdm_refs(nusd)),m(sdm_reff(nusd))
     +    ,m(clu_vois),m(nbclu_vois),nusd,nuclu)
          call aldydl(m,clu_vois)
          call aldydl(m,nbclu_vois)
        endif
        if(wnopo.eq.3.or.wnopo.eq.2)then
          call aldyalc(m,sdm_nbclu(nusd)**2,clu_vois,'cluster voisin')   ! cluster voisins des cluster
          call aldyalc(m,sdm_nbclu(nusd),nbclu_vois,'nb cluster voisin')    ! nombre de clusters voisins des cluster
          call ecrire_fls(buf(1:lbuf),sdm_nbe(nusd),sdm_nbs(nusd),dim
     +     ,xm(sdm_coor(nusd)),m(sdm_som(nusd)),m(sdm_vois(nusd))
     +     ,m(sdm_typ(nusd))
     +    ,m(cluster),m(nbelm),m(sdm_refe(nusd)),m(sdm_refs(nusd))
     +    ,m(sdm_reff(nusd)),sdm_nbclu(nusd),nuclu
     +    ,wsolu,m(sdm_nu_inits(nusd)),m(sdm_nu_inite(nusd))
     +    , m(clu_vois),m(nbclu_vois) )
          call aldydl(m,clu_vois)
          call aldydl(m,nbclu_vois)
        endif
        nma=0
        nmi=nbe
        do j=1,sdm_nbclu(nusd)
          if(dim.eq.2.and.graph)then
            call ctrtxt(0.5,0.5)
            write(buf1,'(i3)')j
            l=longg(buf1)
            call drw3tx(0.5,0.,0)
            call thick(1.)
cx            call txt2d(buf1,l
cx     +          ,xm(bary+dim*(j-1)),xm(bary+dim*(j-1)+1) )
            call drw3tx(0.45,0.,0)
            call ctrtxt(0.,0.)
            call thick(0.01)
          endif
          print*,' cluster',j
     +            ,' nombre d''elements=',m(nbelm+j-1)
     +            ,' reference=',sdm_nu(nusd)
          nmi=min(nmi,m(nbelm+j-1))
          nma=max(nma,m(nbelm+j-1))
        enddo
        print*,'nombre mini=',nmi,' nombre maxi=',nma
        if(nmi.gt.0)then
          print*,'rapport maxi=',float(nma)/float(nmi)
        endif
        nmoy=float(nbe)/float(nbcluster)
        print*,'% erreur d''equilibrage esperee=',errequ*100.,' %'      #FR
C       print*,'% asked error on balancing=',errequ*100.,' %'           #GB
        print*,'% erreur d''equilibrage mesuree=',                      #FR
C       print*,'% mesured error on balancing=',                         #GB
     +     100.*float(nma-nmi)/float(nmoy),' %'
        if(float(nma-nmi)/float(nmoy).gt.errequ)then
          print*,'  SORRY....'
        else
          print*,'  GOOD....'
        endif
        nuclu=nuclu+sdm_nbclu(nusd) ! numero du premier cluster du sdm suivant
c       deallocations pour le prochain sdm
        call aldydl(m,points)
        call aldydl(m,poids)
        call aldydl(m,cluster)
        call aldydl(m,bary)
        call aldydl(m,nbelm)
      enddo

      if(dim.eq.2.and.graph)then
        call szscrn(xmin,xmax,ymin,ymax)
c       ecrit le nom de l'objet
        buf1='  BLOC + NUEE  "'//buf(1:lbuf)//'"    ='
cx        buf1='  BLOC         "'//buf(1:lbuf)//'"    ='
        l=16+lbuf+6
        if(nmi.gt.0)xxx=float(nma)/float(nmi)
        write(buf1(l:),'(f6.3)')xxx
        l=l+6
        call ctrtxt(0.,0.)
        xmin=xmin+0.05*(xmax-xmin)
        ymin=ymin+0.05*(ymax-ymin)
        call txtsrn(buf1(1:l),l,xmin,ymin)
        ymin=ymin+0.05*(ymax-ymin)
        date=kinfo('DATE')
        heure=kinfo('HEURE')
        buf1='19'//date(1:2)//'/'//date(3:4)//'/'//date(5:6)
     +      //'     '
     +      //heure(1:2)//'h '//heure(3:4)//'mn '//heure(5:6)//'s'
        call txtsrn(buf1(1:21),21,xmin,ymin)
        call update
        call dsplay(0)
      endif
c     deallocations pour le prochain objet
      call aldydl(m,refs)
      call aldydl(m,nu_inits)
      call aldydl(m,refe)
      call aldydl(m,nu_inite)
      call aldydl(m,reff)
      call aldydl(m,coor)
      call aldydl(m,som)
      call aldydl(m,vois)
      call aldydl(m,typ)
      do nusd=1,nbsdm  ! pour tous les sous domains
        call aldydl(m,sdm_refs(nusd))
        call aldydl(m,sdm_refe(nusd))
        call aldydl(m,sdm_reff(nusd))
        call aldydl(m,sdm_coor(nusd))
        call aldydl(m,sdm_som(nusd))
        call aldydl(m,sdm_vois(nusd))
        call aldydl(m,sdm_typ(nusd))
        call aldydl(m,sdm_nu_inite(nusd))
        call aldydl(m,sdm_nu_inits(nusd))
      enddo
      call aldyimc(m)
      call ppause
      if(dim.eq.2.and.graph)then
        call enddev(abs(idev))
      endif
      goto 3
999   continue
cx      close(10)
      stop 'decomp'
      end
c--------------------------------------------------------------------------
      subroutine qualite(nbe,nbs,dim,coor,som,vois,typ,cluster
     +       ,nbcluster,nbelm)
      integer nbe,nbs,dim,nbcluster
      integer som(dim+1,nbe),cluster(nbe),vois(dim+1,nbe),typ(nbe)
      integer nbelm(nbcluster)
      real coor(dim,nbs)
      include 'decomp_gros_param.ins'
      real     volumeg,surfacet
      external volumeg,surfacet
      integer nbside,subtyp
      external nbside,subtyp
       
      real v(mxcluster)
      real s(mxcluster)
      integer nbfront(mxcluster)    ! nombre d'elements frontieres
      integer i,k,vv,f,nbsides
      real pi,qmin1,qmin2,q1,q2,qmax1,qmax2,qmoy1,qmoy2
      logical bool
      data pi/3.141592653/
          
      print*,'Calcul de la qualite'
      do i=1,nbcluster
        v(i)=0.
        s(i)=0.
        nbfront(i)=0
      enddo
      nbsides=nbside(typ(1))
      do i=1,nbe
        k=cluster(i)
        v(k)=v(k)+volumeg(som(1,i),typ(i),coor,dim,nbs)
        do f=1,nbsides
          vv=abs(vois(f,i))
          if(vv.ne.0)then
            if(cluster(vv).ne.k)then
              s(k)=s(k)+surfacet(som(1,i),typ(i),coor,dim,nbs,f)
              nbfront(k)=nbfront(k)+1   ! i est frontalier
            endif
          else 
            s(k)=s(k)+surfacet(som(1,i),typ(i),coor,dim,nbs,f)
          endif
        enddo
      enddo
      qmin1=1.e+30
      qmin2=1.e+30
      qmax1=0.
      qmax2=0.
      qmoy1=0.
      qmoy2=0.
      do i=1,nbcluster
       if(s(i)**2.gt.0. .and. v(i).gt.0.)then
        if(dim.eq.2)then
          q1=4.*pi*v(i)/(s(i)**2)  ! qualite / cercle
          q2=16.*v(i)/(s(i)**2)    ! qualite / carre
        else
          q1=6.*sqrt(pi)*v(i)/(s(i)**1.5)  ! qualite / cercle
          q2=(6.**1.5)*v(i)/(s(i)**1.5)    ! qualite / carre
        endif
       endif
        print*,i,' degradation/cercle=',1./q1
     +         ,'  degradation/carre =',1./q2
        qmin1=min(qmin1,q1)
        qmin2=min(qmin2,q2)
        qmax1=max(qmax1,q1)
        qmax2=max(qmax2,q2)
        qmoy1=qmoy1+q1
        qmoy2=qmoy2+q2
        if(nbelm(i).gt.0)then
          print*,'   rapport nbelm_frontaliers/nbelm='
     +        ,float(nbfront(i))/nbelm(i)
        endif
      enddo
      do i=1,nbcluster
        print*,i,' nbelm=',nbelm(i),' frontaliers=',nbfront(i)
      enddo
      qmoy1=qmoy1/nbcluster
      qmoy2=qmoy2/nbcluster
      print*,' minimum degradation/cercle=',1./qmax1  ! degradation / cercle
      print*,' minimum degradation/carre =',1./qmax2  ! degradation / carre
      print*,' degradation/cercle moyenne=',1./qmoy1  ! degradation / cercle
      print*,' degradation/carre  moyenne=',1./qmoy2  ! degradation / carre
      print*,' maximum degradation/cercle=',1./qmin1  ! degradation / cercle
      print*,' maximum degradation/carre =',1./qmin2  ! degradation / carre
      end
c--------------------------------------------------------------------------
      subroutine qnubary(points,n,dim,bary,poids,nbelm,nbcluster
     +          ,cluster)
      integer n,nbcluster,dim
      integer cluster(n),nbelm(nbcluster)
      real points(dim,n),bary(dim,nbcluster),poids(n)
        
      include 'decomp_gros_param.ins'
      integer i,k,kk
cx      real weight(mxcluster)
        
      print*,'qnubary'     
      do i=1,nbcluster
        do kk=1,dim
          bary(kk,i)=0.
        enddo
        nbelm(i)=0
cx        weight(i)=0.
      enddo
      do i=1,n
        k=cluster(i)
        do kk=1,dim
cx          bary(kk,k)=bary(kk,k)+points(kk,i)*poids(i)
          bary(kk,k)=bary(kk,k)+points(kk,i)
        enddo
        nbelm(k)=nbelm(k)+1
cx        weight(k)=weight(k)+poids(i)  ! somme des ponderations pour le cluster
      enddo
      do k=1,nbcluster
        do kk=1,dim
cx          if(weight(k).gt.0.) bary(kk,k)=bary(kk,k)/weight(k)
          if(nbelm(k).gt.0.) bary(kk,k)=bary(kk,k)/nbelm(k)
        enddo
      enddo
      end
c--------------------------------------------------------------------------
      subroutine qnunbclu(nbsdm,nbcluster,sdm_nb,sdm_nbclu)
      integer nbcluster
      integer nbsdm,sdm_nbclu(nbsdm),sdm_nb(nbsdm)
      include 'decomp_gros_param.ins'

      integer k,j,histo(0:mxsdm),ss,nbp,mk

c     calcul du nombre de clusters SDM_NBCLU pour chaque sous-domaine
      nbp=0
      do j=1,nbsdm
        sdm_nbclu(j)=0
        nbp=nbp+sdm_nb(j)
      enddo
      do j=1,nbsdm
        sdm_nbclu(j)=nint(float(nbcluster*sdm_nb(j))/float(nbp))
        sdm_nbclu(j)=min(max(1,sdm_nbclu(j)),nbcluster)
        histo(j)=int(float(sdm_nb(j))/float(sdm_nbclu(j)))
      enddo
      ss=0
      do j=1,nbsdm
        ss=ss+sdm_nbclu(j)
      enddo
      print*,'AVANT'
      do j=1,nbsdm
        print*,'Sous domain',j,' nombre clusters=',sdm_nbclu(j)
     +        ,' nombre d''elements/cluster=',histo(j)
      enddo
1     continue
      print*,'ss=',ss,' nbcluster=',nbcluster
      if(ss.gt.nbcluster)then   ! si on creer trop de clusters
        mk=histo(1)
        k=1
        do j=2,nbsdm        ! recheche du plus grand  k
          if(histo(j).gt.mk)then
            mk=histo(j)
            k=j
          endif
        enddo
        sdm_nbclu(k)=sdm_nbclu(k)-1    ! on lui retire un cluster
        ss=ss-1            ! un cluster de moins au total
        histo(k)=int(float(sdm_nb(k))/float(sdm_nbclu(k)))
        print*,'retire 1 cluster a',k,' il en reste:',sdm_nbclu(k)
     +        ,' nombre d''elements/cluster=',histo(k)
        goto 1
      elseif(ss.lt.nbcluster)then  ! si on creer pas asser de clusters
        mk=histo(1)
        k=1
        do j=2,nbsdm        ! recheche du plus petit  k
          if(histo(j).lt.mk)then
            mk=histo(j)
            k=j
          endif
        enddo
        sdm_nbclu(k)=sdm_nbclu(k)+1    ! on lui ajoute un cluster
        ss=ss+1            ! un cluster de plus au total
        histo(k)=int(float(sdm_nb(k))/float(sdm_nbclu(k)))
        print*,'ajoute 1 cluster a',k,' il en reste:',sdm_nbclu(k)
     +        ,' nombre d''elements/cluster=',histo(k)
        goto 1
      endif
      do j=1,nbsdm
        print*,'Sous domain',j,' nombre clusters=',sdm_nbclu(j)
     +        ,' nombre d''elements/cluster=',histo(j)
     +        ,' nombre moyen:',float(histo(j))/sdm_nbclu(j)
      enddo
      end
c--------------------------------------------------------------------------
      subroutine nb_sdm(nbsdm,refe,nbe,sdm_nu)
      include 'decomp_gros_param.ins'
      integer nbsdm,nbe,refe(nbe),sdm_nu(mxsdm)
          
      integer i,j

c     compte le nombre de sous domains ---> sdm_nu , nbsdm

      nbsdm=0
      do i=1,nbe
        if(nbsdm.lt.mxsdm)then
          nbsdm=nbsdm+1
          sdm_nu(nbsdm)=refe(i)
        else
          call compress(sdm_nu,nbsdm)   ! tri et comprime sdm_nu et met a jour nbsdm
          if(nbsdm.lt.mxsdm)then
            nbsdm=nbsdm+1
            sdm_nu(nbsdm)=refe(i)
          else
            print*,'BEAUCOUP TROP DE SOUS_DOMAINES >',mxsdm
            print*,'sdm_nu=',(sdm_nu(j),j=1,nbsdm)
            stop
          endif
        endif
      enddo
      call compress(sdm_nu,nbsdm)  ! tri et comprime sdm_nu et met a jour nbsdm
      end
c--------------------------------------------------------------------------
      subroutine equilibre(nbe,nbs,dim,som,vois,typ,coor,cluster,nbelm
     +      ,nbcluster,bary,points,poids,maxiter,bool,debug,errequ)
      integer nbe,nbs,nbcluster,dim,maxiter
      integer som(dim+1,nbe),vois(dim+1,nbe),typ(nbe)
      integer cluster(nbe),nbelm(nbcluster)
      real   bary(dim,nbcluster),points(dim,nbe),poids(nbe)
      real coor(dim,nbs),errequ
      logical bool,debug
c   in:  TOUT
c  in/out: nbelm,cluster 
      include 'decomp_gros_param.ins'
      integer limitsup,limitinf
       
      integer i,ii,j,jj,k,kk,v,vv,ik,nbcolo
      integer compte,clui
      integer base,flagb,baseb,long,suivant,preced
      integer boule(mxp),nup(mxp)
      integer nvmax,nvmin,nv,nmoy
      integer iter,nbsides,nbsstyp
      integer front(mxcluster)  ! tetes de listes des frontaliers
      integer nb(mxcluster)     !  nb elements de la liste des frontaliers
      integer tetes(mxcluster)  
      integer f,s,nbsf,lsf(12)
      integer fs(4,4,5)
      integer nbside,subtyp
      external nbside,subtyp
c     sommets des faces selon le typ
      data    fs/ 2,0,0,0   ! typ=1  rien
     +           ,1,0,0,0
     +           ,0,0,0,0
     +           ,0,0,0,0
c
     +           ,2,0,0,0    ! typ=2   segment
     +           ,1,0,0,0
     +           ,0,0,0,0
     +           ,0,0,0,0
c
     +           ,2,3,0,0    ! typ=3  trian
     +           ,3,1,0,0
     +           ,1,2,0,0
     +           ,0,0,0,0
c
     +           ,4,3,2,0    ! typ=4 tetra
     +           ,1,3,4,0
     +           ,4,2,1,0
     +           ,1,2,3,0    
c
     +           ,1,2,0,0    ! typ=5 quadrangle
     +           ,2,3,0,0
     +           ,3,4,0,0
     +           ,4,1,0,0    /
       
      bool=.false.
      call aldyalc(m,nbe,flagb,'flagb')  ! flag pour les boules
      call aldyalc(m,nbe,suivant,'suivant')  !  pour les frontalier
      call aldyalc(m,nbe,preced,'preced')  !  pour les frontalier
      do i=1,nbe
        m(flagb+i-1)=-1
      enddo        
c  A partir d'un element i frontalier d'un cluster, on va suivre la frontiere du cluster de i
c   en prenant les voisins de i qui sont frontaliers du cluster
c  A chaque simplex frontalier i ainsi trouve on va le faire passe dans le cluster voisin
c    si le nombre d'elements du cluster i est > nombre d'elements
c    du cluster voisin 

      base=0
      baseb=0
      compte=nbe
      iter=0
      nmoy=int(float(nbe)/nbcluster)+1   ! nombre moyen d'elements par cluster
      limitsup=int(nmoy*(1.+0.5*errequ))+1
      limitinf=int(nmoy*(1.-0.5*errequ))-1
      limitinf=max(limitinf,2)
      print*,'limit sup=',limitsup
      print*,'limit inf=',limitinf
      print*,'nmoy     =',nmoy
      nbsides=nbside(typ(1))  ! nombre de cotes des simplex
      nbsstyp=nbside(subtyp(typ(1)))  ! nombre de cotes des faces des simplex
      call fr_init(0,nbe,dim,vois,typ,cluster,nbcluster
     +            ,m(suivant),m(preced)
     +            ,nbelm,bary,points,poids,front) ! init  frontiere des clusters
1     continue
      iter=min(iter+1,mxiter)
      print*,'LOOP',iter,'   equilibrage',compte
cx      call qnubary(points,nbe,dim,bary,poids,nbelm,nbcluster
cx     +          ,cluster)
      do i=1,nbcluster
        tetes(i)=i
        nb(i)=nbelm(i)
      enddo
      call heapi2(nb,tetes,nbcluster) ! tri par nombre croissante
      compte=0
      do kk=nbcluster,1,-1
        clui=tetes(kk)
        ii=front(clui)
        do while(ii.gt.0)  ! ii=simplex frontalier suivant
          if(nbelm(clui).le.limitinf.or.nbelm(clui).ge.limitsup)then
            nbsf=0
            do f=1,nbsides  ! pour toutes les faces de ii
              if(vois(f,ii).ne.0)then
                if(cluster(abs(vois(f,ii))).ne.clui)then  ! f face frontiere
                  do s=1,nbsstyp  ! pour tous les sommets de la face frontiere
                    nbsf=nbsf+1  ! un sommet frontiere de plus
                    lsf(nbsf)=fs(s,f,typ(ii)) ! ajoute le numero d'un sommet de la face frontiere f
                  enddo
                endif
               endif
            enddo
            call compress(lsf,nbsf)
            do s=1,nbsf  ! pour tous les sommets des faces frontalieres du simplex ii
              jj=lsf(s)  ! jj sommet frontalier de ii
              call bouleq(som(jj,ii),ii,dim,boule,nup,long,mxp
     +             ,som,vois,typ,nbe,m(flagb),baseb)
              nvmax=0
              nvmin=nbe
              nv=0
              do k=1,long ! pour touts les simplex de la boule
                v=boule(k)
                if(cluster(v).ne.clui)then ! v est dans un autre cluster
                  nvmax=max(nvmax,nbelm(cluster(v)))  ! nombre d'elements dans cluster different de clui
                  nvmin=min(nvmin,nbelm(cluster(v)))  ! nombre d'elements dans cluster different de clui
                else
                  nv=nv+1   ! nombre d'elements de la boule appartenant a clui
                endif
              enddo
              if(nv.ne.long)then  ! si cluster autre que clui dans la boule
                if(     nvmax.gt.nbelm(clui)+2*(long-nv) ! si il y a a equilibrer
cx     +             .and.nvmax.gt.limitinf/4
     +          )then  ! les simplex des autres cluster  --> clui
                  do k=1,long ! pour touts les simplex de la boule
                    v=boule(k)
                    if(cluster(v).ne.clui
     +              .and.nbelm(cluster(v)).gt.limitinf/2)then ! transfert dans clui
                      nbelm(clui)=nbelm(clui)+1
                      nbelm(cluster(v))=nbelm(cluster(v))-1
                      if(m(suivant+v-1).ge.0)then ! si v est en liste
c                       retire v de sa liste
                        if(m(preced+v-1).gt.0)then
                          m(suivant+m(preced+v-1)-1)=m(suivant+v-1)   
                        else
                          front(cluster(v))=m(suivant+v-1)
                        endif
                        if(m(suivant+v-1).gt.0)then
                          m(preced+m(suivant+v-1)-1)=m(preced+v-1)
                        endif
                      endif
c                     insert v avant ii
                      if(m(preced+ii-1).gt.0)then
                        m(suivant+m(preced+ii-1)-1)=v
                      else
                        front(cluster(ii))=v
                      endif
                      m(preced+v-1)=m(preced+ii-1)
                      m(suivant+v-1)=ii
                      m(preced+ii-1)=v
                      cluster(v)=clui  ! voisin --> clui
                      do f=1,nbsides ! pour tous les cotes du simplex
                        vv=abs(vois(f,v))
                        if(vv.ne.0)then                ! la face f est-elle frontaliere?
                          if(cluster(vv).ne.cluster(v))then   ! si f est une face frontiere 
                            if(m(suivant+vv-1).eq.-1)then       ! si on n'est pas passe par v
                              m(suivant+vv-1)=front(cluster(vv)) ! chaine v dans la liste des frontaliers
                              m(preced+vv-1)=0
                              if(front(cluster(vv)).gt.0)then
                                m(preced+front(cluster(vv))-1)=vv
                              endif
                              front(cluster(vv))=vv
                            endif
                          endif
                        endif
                      enddo 
                      compte=compte+1
                      if(debug)then
                        call ligh3(-1,-1,0)
                        call thick(1.)
                        call mov2to(coor(1,som(1,v)),coor(2,som(1,v)))
                        call lin2to(coor(1,som(2,v)),coor(2,som(2,v)))
                        call lin2to(coor(1,som(3,v)),coor(2,som(3,v)))
                        call lin2to(coor(1,som(1,v)),coor(2,som(1,v)))
                        call ligh3(-1,-1,1)
                        if(nbcolo.gt.8)then
                          call inbcol(nbcolo)
                          ik= mod(clui*7,nbcolo-1)+1    ! numero de couleur
                          call ligh3(-1,-1,ik)
                        endif
                        call thick(0.01)
                        call mov2to(coor(1,som(1,v)),coor(2,som(1,v)))
                        if(som(3,v).eq.som(jj,ii)) call thick(1.)
                        call lin2to(coor(1,som(2,v)),coor(2,som(2,v)))
                        call thick(0.01)
                        if(som(1,v).eq.som(jj,ii)) call thick(1.)
                        call lin2to(coor(1,som(3,v)),coor(2,som(3,v)))
                        call thick(0.01)
                        if(som(2,v).eq.som(jj,ii)) call thick(1.)
                        call lin2to(coor(1,som(1,v)),coor(2,som(1,v)))
                        call thick(1.)
                        call txt2d('G',1,bary(1,clui),bary(2,clui))
                        call thick(0.01)
                      endif
                    endif
                  enddo
                endif
              endif
            enddo
          endif
          ii=m(suivant+ii-1)  ! frontalier suivant
        enddo
      enddo
      if(compte.ne.0.and.iter.lt.maxiter)then
        call fr_init(1,nbe,dim,vois,typ,cluster,nbcluster
     +            ,m(suivant),m(preced)
     +            ,nbelm,bary,points,poids,front) ! init  chainage arriere seulement
        goto 1
      endif
      bool=iter.ge.maxiter
      call aldydl(m,flagb)
      call aldydl(m,suivant)
      call aldydl(m,preced)
      end
c-----------------------------------------------------------------------
      subroutine bouleq(p,tdep,dim,boule,nup,long,longmax,som,vois,typ
     +                 ,nbe,flag,base)
      integer longmax,nbe,dim
      integer p,tdep,boule(longmax),nup(longmax),long
      integer som(dim+1,nbe),vois(dim+1,nbe) ,typ(nbe)
      integer flag(nbe),base
c     
c     but : chercher tous les tetraedres ayant p comme sommet (boule)
c     in : p le point 
c          tdep un simplex contenant p
c     out : boule : boule des long element cherches 
c           nup   : numero du point p pour chaque element de la boule

      integer nbside,subtyp
      external nbside,subtyp
      integer k,haut,bas,indp,v,t

      haut=0
      long=1
      base=base+1      ! on deflagge tout
      boule(long)=tdep ! simplex de depart appartient a la boule
      flag(tdep)=base  ! flagge simplex de depart
1     continue 
      bas=haut+1
      haut=long
      if(haut.ge.bas)then
        do indp=bas,haut   ! pour tous les simplex non encore traites de la pile
          t=boule(indp)    ! simplex a traiter
          do k=1,nbside(typ(t))   ! pour toutes les faces du simplex
            if(som(k,t).ne.p)then   ! sauf celle qui est en face de p 
              v=abs(vois(k,t))   ! voisin par une face adjacente au point p
              if(v.ne.0)then
                if(flag(v).lt.base)then   ! si non flagge
                  long=long+1             ! on l'empile
                  if(long.gt.longmax)then   !  overflow 
                    long=longmax
                    stop 'BOULEQ overflow boule'
                  endif
                  boule(long)=v    ! simplex de la boule
                  flag(v)=base
                endif
              endif
            else
              nup(indp)=k   ! numero du centre de la boule
            endif
          enddo
        enddo
        goto 1
      endif 
      end
c-----------------------------------------------------------------------
      subroutine fr_init(code,nbe,dim,vois,typ,cluster,nbcluster
     +                   ,suivant,preced
     +                   ,nbelm,bary,points,poids,front)
      integer code,nbe,nbcluster,dim
      integer vois(dim+1,nbe),cluster(nbe),suivant(nbe),preced(nbe)
      integer nbelm(nbcluster),typ(nbe),front(nbcluster)
      real bary(dim,nbcluster),points(dim,nbe),poids(nbe)
c     IN: tdep

      include 'decomp_gros_param.ins'
      integer ptt,f,i,j,k,kk,clu,v,t,crit,indx
      integer nbsides
      real d
      real scoef(mxcluster)
      integer nbside,subtyp
      external nbside,subtyp
           
      nbsides=nbside(typ(1))  ! nombre de cotes des simplex
      if(code.eq.0)then ! on fait tout
        do t=1,nbe
          suivant(t)=-1   ! suivant non initialise
        enddo
        do i=1,nbcluster
          front(i)=0      ! pointeur vide
        enddo
        do t=1,nbe
          do f=1,nbside(typ(t)) ! pour tous les cotes du simplex
            v=abs(vois(f,t))
            if(v.ne.0)then                ! la face f est-elle frontaliere?
              if(cluster(v).ne.cluster(t))then   ! si f est une face frontiere 
                if(suivant(t).eq.-1)then       ! si on n'est pas passe par t 
                   suivant(t)=front(cluster(t))  ! chaine t dans la liste des frontaliers
                   front(cluster(t))=t
                endif
                if(suivant(v).eq.-1)then       ! si on n'est pas passe par v
                  suivant(v)=front(cluster(v)) ! chaine v dans la liste des frontaliers
                  front(cluster(v))=v
                endif
              endif
            endif
          enddo
        enddo
      else ! on filtre ceux qui sont vraiment frontalier
        do clu=1,nbcluster   ! pour chaque cluster
          t=front(clu)
          do while(t.gt.0)  ! parcourt les elements de la frontiere
            kk=suivant(t)
            k=0
            do f=1,nbsides ! pour tous les cotes du simplex
              v=abs(vois(f,t))
              if(v.ne.0)then                ! la face f est-elle frontaliere?
                if(cluster(v).ne.cluster(t))then   ! si f est une face frontiere 
                  k=k+1
                  if(suivant(v).eq.-1)then       ! si on n'est pas passe par v
                    suivant(v)=front(cluster(v)) ! chaine v dans la liste des frontaliers
                    preced(v)=0
                    if(front(cluster(v)).gt.0)then
                      preced(front(cluster(v)))=v
                    endif
                    front(cluster(v))=v
                    print*,'on rajoute ',v,' dans',cluster(v)
                  endif
                endif
              endif
            enddo 
            if(k.eq.0)then !  t element non frontalier, on le retire de la liste
              if(preced(t).gt.0)then
                suivant(preced(t))=suivant(t)
              else
                front(clu)=suivant(t)
              endif
              if(suivant(t).gt.0)then
                preced(suivant(t))=preced(t)
              endif
              suivant(t)=-1  !  t non initialise
            endif
            t=kk  ! suivant(t)
          enddo
        enddo
      endif
 

c     pour chaque frontiere on va trier / distance au barycentre
      call aldyalc(m,nbe,crit,'crit')
      do clu=1,nbcluster   ! pour chaque cluster
        do k=1,dim
          bary(k,clu)=0.
        enddo
        scoef(clu)=0.
        indx=0   ! nb elements
        j=front(clu)
        do while(j.gt.0)  ! parcourt les elements de la frontiere
          if(cluster(j).ne.clu)then
           print*,'ERREUR clu=',clu,' cluster=',cluster(j)
          endif
cx          scoef(clu)=scoef(clu)+poids(j)  ! somme des ponderations pour le cluster
          do kk=1,dim
cx            bary(kk,clu)=bary(kk,clu)+points(kk,j)*poids(j)
            bary(kk,clu)=bary(kk,clu)+points(kk,j)
          enddo
          indx=indx+1
          j=suivant(j) !  le suivant de j
        enddo
        do k=1,dim
cx        bary(k,clu)=bary(k,clu)/scoef(clu)
          if(indx.gt.0) bary(k,clu)=bary(k,clu)/indx
        enddo
        j=front(clu)
        do while(j.gt.0)   ! parcourt les elements de la frontiere
          d=0.
          do k=1,dim
            d=d+(points(k,j)-bary(k,clu))**2   ! distance au barycentre
          enddo
          xm(crit+j-1)=d
          j=suivant(j) !  le suivant de j
        enddo
        call lsort1(front(clu),suivant,xm(crit),nbe)  ! tri selon criter=distance/bary croissant
        ptt=0
        j=front(clu)
        do while(j.gt.0)     ! fabrique les chainages arrieres
          preced(j)=ptt
          ptt=j
          j=suivant(j)
        enddo
      enddo
      call aldydl(m,crit)
cx      do clu=1,nbcluster
cx        j=front(clu)
cx        print*,'out front(',clu,')=',front(clu)
cx        do while(j.gt.0)  ! parcourt les elements de la frontiere
cx          if(suivant(j).lt.0.or.preced(j).lt.0)then
cx            print*,' erreur  out suivant j=',suivant(j),' j=',j
cx            print*,'              preced j=',preced(j)
cx          endif
cx          j=suivant(j)
cx        enddo
cx      enddo
      end
c--------------------------------------------------------------------------
      subroutine mk_cvx2(nbe,nbs,dim,som,vois,typ,coor,cluster,nbelm
     +      ,nbcluster,changes,errequ)
      integer nbe,nbs,nbcluster,dim,changes
      integer som(dim+1,nbe),vois(dim+1,nbe),typ(nbe)
      integer cluster(nbe),nbelm(nbcluster)
      real coor(dim,nbs),errequ
c   in:  TOUT
c  in/out: nbelm,cluster 
      include 'decomp_gros_param.ins'
      integer flagb,baseb,long,p,clui,i,j,k,l,kk,ll,v,count,nul
      integer changes_old,status,status_old
      integer flags,nbsides
      integer nmoy,binf
      integer mxloop
      parameter(mxloop=1)
      integer boule(mxp),nup(mxp),tas(mxp),clutas(mxp)
      integer nbside,subtyp
      external nbside,subtyp
      
      
      call mk_cvx(nbe,nbs,dim,som,vois,typ,coor,cluster
     +    ,nbelm,nbcluster,status,errequ)
      call aldyalc(m,nbe,flagb,'flagb')  ! flag pour les boules
      call aldyalc(m,nbs,flags,'flags')  ! flag pour les sommets
      baseb=0
      do i=1,nbe
        m(flagb+i-1)=baseb-1
      enddo
      count=0
      do i=1,nbs
        m(flags+i-1)=count
      enddo
      changes_old=nbe 
      status_old=nbe
      nmoy=0
      do i=1,nbcluster
        nmoy=nmoy+nbelm(i)
      enddo
      nmoy=float(nmoy)/float(nbcluster)
      binf=int(nmoy*(1.-errequ))-1
      binf=max(binf,2)
      nbsides=nbside(typ(1))
2     continue
      print*,'LOOP 2  mk_cvx2  '
      changes=0
      count=count+1
      do i=1,nbe   ! pour tous les elements
        clui=cluster(i)
        if(nbelm(clui).ge.binf)then  ! on ne s'interesse qu'aux asser gros cluster
                                     ! car on ne peut que lui retirer des elements
          do j=1,nbsides   ! pour chaques sommets de l'element i
            p=som(j,i)
            if(m(flags+p-1).lt.count)then   ! si sommet non traite
              m(flags+p-1)=count  ! on le flag
              call bouleq(p,i,dim,boule,nup,long,mxp  ! boule autour de p contenant i
     +           ,som,vois,typ,nbe,m(flagb),baseb)
              ll=0
              nul=0
              do k=1,long
                kk=boule(k)
                l=nup(k) ! numero du sommet centre de la boule
                if(cluster(kk).ne.clui) GOTO 22   ! toute la boule doit etre dans le meme cluster
                v=abs(vois(l,kk))      ! voisin oppose au centre de la boule
                if(v.ne.0)then
                  if(cluster(v).ne.clui)then
                    ll=ll+1
                    tas(ll)=kk  ! on garde les elements suceptibles de changer de cluster
                    clutas(ll)=cluster(v)  ! cluster dans lequel l'element kk va partir
                  endif
                else
                  nul=nul+1
                endif
              enddo
              if(2*(ll+nul).ge.long    ! si majorite de voisins hors du cluster
     +           .and.nbelm(clui).ge.max(ll,binf))then  ! si il reste suffisament d'elements
                do k=1,ll
                  kk=tas(k)
                  v=clutas(k)    ! on met l'element dans le cluster voisin
                  if(nbelm(v).ge.binf)then
                    nbelm(clui)=nbelm(clui)-1
                    nbelm(v)=nbelm(v)+1
                    cluster(kk)=v
                  endif
                enddo
                changes=changes+1
              endif
            endif
22          continue
          enddo
        endif
      enddo
      call mk_cvx(nbe,nbs,dim,som,vois,typ,coor,cluster
     +    ,nbelm,nbcluster,status,errequ)
      print*,'   changes=',changes,' status=',status
      if( changes.gt.0.and.changes.lt.changes_old)then
        changes_old=changes
        goto 2
      endif
      if(status.gt.0 .and.status.lt.status_old)then
        status_old=status
        goto 2
      endif
      call aldydl(m,flags)
      call aldydl(m,flagb)
      end       
c--------------------------------------------------------------------------
      subroutine mk_cvx(nbe,nbs,dim,som,vois,typ,coor,cluster,nbelm
     +      ,nbcluster,status,errequ)
      integer nbe,nbs,nbcluster,dim,status
      integer som(dim+1,nbe),vois(dim+1,nbe)
      integer cluster(nbe),nbelm(nbcluster),typ(nbe)
      real coor(dim,nbs),errequ
c   in:  TOUT
c  in/out: nbelm,cluster 
      include 'decomp_gros_param.ins'
      integer nbside,subtyp
      real surfacet
      external nbside,subtyp,surfacet
       
      integer i,j,k,ik,l,l1,r(4),r1(4),ext,v,in,clui,flag,base
      integer nbsides,nmoy,binf
      logical bool
      real ss,ssin,ssou,sss
      integer nxt3(3)
      data nxt3/2,3,1/
      
      call aldyalc(m,nbe,flag,'mk_cvx flag')  ! flag pour les elements
      do k=1,nbcluster
        nbelm(k)=0
      enddo
      do k=1,nbe
        nbelm(cluster(k))=nbelm(cluster(k))+1     ! on recompte les elements des clusters
      enddo
      do k=1,nbcluster
        if(nbelm(k).eq.0)then
          print*,' LE CLUSTER',k,' etait VIDE!!'
        endif
      enddo
      do i=1,nbe
        m(flag+i-1)=-1
      enddo 
      base=0
      status=0
      nbsides=nbside(typ(1))
22    continue
      print*,'LOOP  mk_cvx'
      bool=.false.
      nmoy=0
      do i=1,nbcluster
        nmoy=nmoy+nbelm(i)
      enddo
      nmoy=float(nmoy)/float(nbcluster)
      binf=int(nmoy*(1.-errequ))-1
      binf=binf/2
      binf=max(binf,2)
c     debut convexification
      do i=1,nbe
        clui=cluster(i)
        if(nbelm(clui).ge.binf)then  ! on ne s'interesse qu'aux asser gros
          l=0                     ! car on ne peut que lui retirer des elements
          ext=0 ! pas de voisins sur exterieur
          in=0  ! nb voisin du meme cluster
c         on a la relation: nbsides=in+ext+l1  
          do j=1,nbsides
            v=abs(vois(j,i))
            if(v.ne.0)then
              if(cluster(v).ne.clui)then  ! voisin appartenent a un autre cluster
                l=l+1
                r(l)=cluster(v)
                r1(l)=r(l)
              else
                in=in+1
              endif
            else
              ext=ext+1      ! nombre de voisins exterieurs
            endif
          enddo
          l1=l   ! l1 --> nombre de voisins n'appartenant pas au cluster i
          if(l1.ne.0)then    ! si il existe un cluster voisin # clui
            call heapi(r1,l1)  ! tri  r1
            do j=l1+1,4
              r1(j)=0
            enddo
            call compress(r,l)  ! tri et comprime r;  l--> nombre de cluster differents
            do j=l+1,4
              r(j)=0
            enddo
            ik=0
            if(in.eq.0)then    ! simplex isole
              ik=r1(1)
              do j=2,l1-1
                if(r1(j).eq.r1(j+1))then
                  ik=r1(j)
                endif
              enddo
            elseif(in.eq.1.and.m(flag+i-1).lt.base)then ! une "pointe" il faut regarder la "forme"
              ssou=0.
              sss=0.
              do j=1,nbsides
                v=abs(vois(j,i))
                if(v.ne.0)then
                  if(cluster(v).ne.clui)then  ! voisin appartenent a un autre cluster
                    ss=surfacet(som(1,i),typ(i),coor,dim,nbs,j)
                    ssou=max(ssou,ss)
                    if(ss.gt.sss)then
                      sss=ss
                      r(1)=cluster(v)
                    endif
                  else
                    ssin=surfacet(som(1,i),typ(i),coor,dim,nbs,j)
                  endif
                endif
              enddo
              if(ssou .gt. ssin)then    ! si frontiere + "grande"
                ik=r(1)                 ! nouveau cluster
                m(flag+i-1)=base
              endif
            elseif(L1.GT.L)then ! si plus de voisins que de clusters #clui
              if(L.eq.1)then  !  tous les voisins appartiennent au meme cluster
                if(L1+1.ge.nbsides .or. ext.gt.0)then
                  ik=r(1)                 ! nouveau cluster
                endif
              elseif(L.eq.2)then  !  voisins appartenent a 2 clusters differents
                if(r1(1).eq.r1(2))then
                  ik=r1(1)
                elseif(r1(2).eq.r1(3))then
                  ik=r1(2)
                endif
              endif
            endif
            if(ik.ne.0.and.nbelm(clui).ge.binf)then
              bool=.true.             ! on a change
              status=status+1
              nbelm(clui)=nbelm(clui)-1  ! retire de l'ancien cluster de i
              nbelm(ik)=nbelm(ik)+1   ! ajoute au nouveau cluster 
              cluster(i)=ik           ! on met le point i dans le cluster voisin
            endif
          endif
        endif
      enddo
      if(bool)then
        goto 22
      endif
      call aldydl(m,flag)
      end
c--------------------------------------------------------------------------
      subroutine mk_cnx(nbe,dim,vois,typ,cluster,nbelm
     +      ,bool,nbcluster,flag,adr,nuface,stcnx,errequ)
      integer nbe,nbcluster,dim,stcnx
      integer vois(dim+1,nbe),cluster(nbe),typ(nbe)
      integer nbelm(nbcluster)
      integer flag(nbe),adr(nbe),nuface(nbe)
      real errequ
      logical bool

      include 'decomp_gros_param.ins'
      integer i,j,k,kk,ptt,f,t,ic,v,cluvide
      integer voisin,nbsides
      integer tri(mxcluster)
      integer cnx(mxcluster)
      logical fait,vide
      integer nbside,subtyp
      external nbside,subtyp
       
999   continue
      print*,' mk_cnx'
      cluvide=0
      bool=.false.
      vide=.false.
      stcnx=0
      do k=1,nbcluster
        tri(k)=0  
        cnx(k)=0
        nbelm(k)=0
      enddo
      do t=1,nbe
        flag(t)=0
        nbelm(cluster(t))=nbelm(cluster(t))+1     ! on recompte les elements des clusters
        tri(cluster(t))=t  ! un simplex du cluster
      enddo
      do i=1,nbcluster
        if(nbelm(i).eq.0)then
          print*,' LE CLUSTER',i,' etait VIDE!!'
          cluvide=i
        endif
      enddo
      nbsides=nbside(typ(1))
      do ic=1,nbcluster    ! pour tous les cluster
        t=tri(ic)          ! on prend un simplex du cluster ic
        if(t.gt.0)then
          ptt=1
          adr(ptt)=t
          nuface(ptt)=0
          flag(t)=cluster(t)    ! on flagge par le numero de cluster
          cnx(cluster(t))=cnx(cluster(t))+1 ! nombre d'elements connexes du cluster de t
        else
          ptt=0
        endif
1       continue
        if(ptt.ge.1)then
          t=adr(ptt)                   ! simplex du sommet de pile 
          nuface(ptt)=nuface(ptt)+1    ! face suivante 
          f=nuface(ptt)                ! f face courante du tetraedre traite 
          if(f.le.nbsides)then  ! si on n'a pas traite toutes les faces 
            v=abs(vois(f,t))           ! voisin par la face f 
            if(v.ne.0) then            ! si le voisin existe 
              if(flag(v).eq.0.and.cluster(v).eq.cluster(t))then   ! si voisin non flager et du meme cluster
                ptt=ptt+1              ! on empile ce voisin 
                adr(ptt)=v      
                nuface(ptt)=0         
                flag(v)=cluster(v)     ! on le flagge par le numero de cluster 
                cnx(cluster(v))=cnx(cluster(v))+1  ! nombre d'elements flagges
              endif
            endif
          else                       ! si on a traiter toutes les faces de t 
            ptt=ptt-1                ! retire t de la pile 
          endif
          goto 1
        endif
      enddo

c     recherche des clusters non connexe
      do i=1,nbcluster
        if(cnx(i).lt.nbelm(i)/2)then  ! on a flagge moins que la moitier
          print*,'cluster ',i,' cnx=',cnx(i),' <0.5*nbelm',nbelm(i)
c         on va inverser les flags pour le cluster i
          do j=1,nbe
            if(cluster(j).eq.i)then
              if(flag(j).eq.i)then
                flag(j)=0
              else
                flag(j)=i
              endif
            endif
          enddo          
        endif
      enddo
c     repartition des elements non flagges dans les clusters voisins
 2    continue
      print*,'LOOP  mk_cnx'
      fait=.false.
      do i=1,nbe    ! on trouve un element voisin d'un cluster
        if(flag(i).ne.cluster(i))then   ! element non flagge
c          print*,'CLUSTER NON CONNEXE',i,flag(i),cluster(i)
c     +           ,nbelm(cluster(i))
          bool=.true.  ! un cluster non connex
          stcnx=stcnx+1
          voisin=0
          if(cluvide.eq.0)then
           do j=1,nbsides   ! pour tous les voisins du simplex i
            v=abs(vois(j,i))
            if(v.ne.0)then
              if(  cluster(v).ne.cluster(i)    ! element d'un autre cluster
     +        .and.cluster(v).eq.flag(v))then  ! et element flagger
                if(voisin.eq.0)then
                  voisin=v   !  l'element v est voisin du cluster de i
                elseif(nbelm(cluster(v))  ! on cherche le plus petit voisin
     +            .le. nbelm(cluster(voisin)))then
                  voisin=v   !  l'element v est voisin du cluster de i
                endif
              endif
            endif
           enddo
           if(voisin.ne.0)then
cx            print*,' on met',i,' du cluster',cluster(i)
cx     +            ,' dans le cluster',cluster(voisin)
            nbelm(cluster(i))     =nbelm(cluster(i))      -1   ! retire de cluster(i)
            nbelm(cluster(voisin))=nbelm(cluster(voisin)) +1   ! ajoute a cluster(v)
            cluster(i)=cluster(voisin)
            flag(i)   =cluster(voisin)
            fait=.true.
           endif
          else
            nbelm(cluster(i))=nbelm(cluster(i)) -1   ! retire de cluster(i)
            nbelm(cluvide)= 1   
            cluster(i)=cluvide
            flag(i)   =cluvide
            cluvide=0
            do j=1,nbcluster
              if(nbelm(j).eq.0)then
                cluvide=j
              endif
            enddo
            fait=.true.
          endif
        endif
      enddo

      if(fait)goto 2

      if(bool)then
       do k=1,nbcluster
        if(cnx(k).ne.nbelm(k))then
        print*,'LE CLUSTER ',k,' N''ETAIT PAS CONNEXE',cnx(k),nbelm(k)
        endif
       enddo
      endif
      do i=1,nbcluster
        nbelm(i)=0
      enddo
      do i=1,nbe
        nbelm(cluster(i))=nbelm(cluster(i))+1
        if(flag(i).ne.cluster(i))then   ! element non flager
          print*,'LE CLUSTER',cluster(i),' RESTE NON CONNEXE!!!'
          goto 999
        endif
      enddo
      do i=1,nbcluster
        if(nbelm(i).eq.0)then
          print*,' LE CLUSTER',i,' est toujours VIDE!!'
          vide=.true.
          do j=nbe,1,-1
            if(nbelm(cluster(j)).gt.2)then
              nbelm(cluster(j))=nbelm(cluster(j))-1
              nbelm(cluster(i))=nbelm(cluster(i))+1
              cluster(j)=i
              goto 123
            endif
          enddo
123       continue
        endif
      enddo
      if(vide)goto 999
      end
c--------------------------------------------------------------------------
ccxx      subroutine mk_cnx(nbe,dim,vois,cluster,nbelm
ccxx     +      ,bool,nbcluster,flag,adr,count)
ccxx      integer nbe,nbcluster,dim
ccxx      integer vois(dim+1,nbe),cluster(nbe)
ccxx      integer nbelm(nbcluster)
ccxx      integer flag(nbe),adr(nbe),count(nbe)
ccxx      logical bool
ccxx
ccxx      include 'decomp_gros_param.ins'
ccxx      integer i,j,k,ptt,f,t,ic,ii,iter
ccxx      integer voisins(mxcluster)
ccxx      integer tri(mxcluster)
ccxx       
ccxxc     debut connexification
ccxx      iter=0
ccxx999   continue
ccxx      bool=.false.
ccxx      do i=1,nbe
ccxx        flag(i)=0
ccxx      enddo
ccxx      do k=1,nbcluster
ccxx        tri(k)=0  
ccxx      enddo
ccxx      do t=1,nbe
ccxx        tri(cluster(t))=t       ! un triangle du cluster
ccxx      enddo
ccxx      do ic=1,nbcluster    ! pour tous les cluster
ccxx        ptt=1
ccxx        t=tri(ic)       ! on prend un triangle du cluster ic
ccxx        adr(ptt)=t
ccxx        count(ptt)=0
ccxxc        print*,' ic=',ic,' t=',t
ccxx        flag(t)=cluster(t)    ! on flag par le numero de cluster
ccxx1       continue
ccxx        if(ptt.ge.1)then
ccxx          t=adr(ptt)              ! triangle du sommet de pile 
ccxxc          print*,' traite',t,' flag=',flag(t)
ccxxc     +                                  ,' cluster=',cluster(t)
ccxx          count(ptt)=count(ptt)+1    ! face suivante 
ccxx          f=count(ptt)               ! f face courante du tetraedre traite 
ccxx          if(f.le.dim+1)then         ! si on n'a pas traite toutes les faces 
ccxx            i = vois(f,t)            !  voisin par la face f 
ccxx            if(i.gt.0) then          ! si le voisin existe 
ccxx              if(flag(i).eq.0.and.cluster(i).eq.cluster(t))then   ! si voisin non flager et du meme cluster
ccxx                ptt=ptt+1                     ! on empile ce voisin 
ccxx                adr(ptt)=i      
ccxx                count(ptt)=0
ccxx                flag(i)=cluster(i)   ! on le flag par le numero de cluster 
ccxx              endif
ccxx            endif
ccxx          else                       ! si on a traiter les 3 faces de t 
ccxx            ptt=ptt-1                ! retire t de la pile 
ccxx          endif
ccxx          goto 1
ccxx        endif
ccxx      enddo
ccxxc     recherche des clusters non connexe
ccxx      do k=1,nbcluster
ccxx        voisins(k)=0  ! cluster voisins 
ccxx      enddo
ccxx      do i=1,nbe    ! on trouve un element voisin d'un cluster
ccxx          if(flag(i).ne.cluster(i))then   ! element non flager
ccxxc            print*,'CLUSTER NON CONNEXE',i,flag(i),cluster(i)
ccxxc     +             ,nbelm(cluster(i))
ccxx            bool=.true.
ccxx            flag(i)=-cluster(i)   ! marque les elements a repartir
ccxx            ii=i
ccxx            if(voisins(cluster(ii)).eq.0)then  ! si on connait un element voisin du cluster de ii
ccxx              do j=1,dim+1   ! pour tous les voisins
ccxx                k=abs(vois(j,ii))
ccxx                if(k.gt.0)then
ccxx                  if(  cluster(k).ne.cluster(ii)    ! element d'un autre cluster
ccxx     +            .and.cluster(k).eq.flag(k))then  ! et element flager
ccxx                    if(voisins(cluster(ii)).eq.0)then
ccxx                      voisins(cluster(ii))=k   !  l'element k est voisin du cluster de i
ccxx                    elseif(nbelm(cluster(k))  ! on cherche le plus petit voisin
ccxx     +                .lt. nbelm(cluster(voisins(cluster(ii)))))then
ccxx                      voisins(cluster(ii))=k   !  l'element k est voisin du cluster de i
ccxx                    endif
ccxx                  endif
ccxx                endif
ccxx              enddo
ccxx            endif
ccxx          endif
ccxx      enddo
ccxx      if(bool)then
ccxx        if(iter.eq.0)then
ccxx          print*,'CLUSTER NON CONNEXE'
ccxx          do i=1,nbe
ccxx              if(flag(i).eq.-cluster(i))then
ccxx                if(voisins(cluster(i)).ne.0)then
ccxx                  k=abs(voisins(cluster(i)))
ccxxc                  print*,' on met',i,' du cluster',cluster(i)
ccxxc     +                ,' dans le cluster',cluster(k)
ccxx                  nbelm(cluster(i))=nbelm(cluster(i))-1   ! retire de cluster(i)
ccxx                  cluster(i)=cluster(k)
ccxx                  flag(i)=cluster(k)
ccxx                  nbelm(cluster(k))=nbelm(cluster(k))+1   ! ajoute a cluster(k)
ccxx                endif
ccxx              endif
ccxx          enddo
ccxx        else
ccxx          print*,'APRES MODIF: CLUSTER NON CONNEXE'
ccxx        endif
ccxxc       fin connexification
ccxx        do k=1,nbcluster
ccxx          nbelm(k)=0.
ccxx        enddo
ccxx        do i=1,nbe
ccxx            k=cluster(i)
ccxx            nbelm(k)=nbelm(k)+1
ccxx        enddo
ccxx        iter=iter+1
ccxx        if(iter.eq.1)goto 999  ! verification connexite
ccxx      else
ccxx        print*,'CLUSTER CONNEXE'
ccxx      endif
ccxx      if(iter.ge.1)bool=.true.
ccxx      end
c--------------------------------------------------------------------------
      subroutine draw_mesh(dim,nbs,nbe,coor,som,vois,typ,cluster)
      integer nbs,nbe,dim
      real coor(dim,nbs)
      integer som(dim+1,nbe),cluster(nbe),vois(dim+1,nbe),typ(nbe)
       
      integer i,j,k,ik,nbcolo,v
      real x(3),y(3)
      real xmin,xmax,ymin,ymax
      integer nbside,subtyp
      external nbside,subtyp
      integer next(3)
      data next/2,3,1/
       
      if(dim.eq.3)return
      call szscrn(xmin,xmax,ymin,ymax)
      call defvoir(coor,nbs,xmin,ymin,xmax,ymax)
      call clean
      call inbcol(nbcolo)
      call draw3(1)
      call thick(0.01)
      do i=1,nbe
          k=cluster(i)               ! numero de sous domaine
          ik= mod(k*7,nbcolo-1)+1    ! numero de couleur
          do j=1,3
            x(j)=coor(1,som(j,i))
            y(j)=coor(2,som(j,i))
          enddo
          if(nbcolo.gt.8)then
            call ligh3(-1,-1,ik)
            call debfac(0)
            call mov2to(x(1),y(1))
            do j=2,3
              call lin2to(x(j),y(j))
            enddo
            call finfac
          endif
          call setcol(1.,0.,0.)
          call mov2to(x(1),y(1))
          do j=2,3
            call lin2to(x(j),y(j))
          enddo
          call lin2to(x(1),y(1))
      enddo
      call draw3(0)
      call thick(1.)
      if(nbcolo.gt.8)then
        call setcol(0.5,1.,0.5)
      endif
      do i=1,nbe
        do j=1,nbside(typ(i))
          v=abs(vois(j,i))
          if(v.ne.0)then
            if(cluster(v).ne.cluster(i))then
              call mov2to(coor(1,som(next(j),i))
     +                    ,coor(2,som(next(j),i)))
              call lin2to(coor(1,som(next(next(j)),i))
     +                    ,coor(2,som(next(next(j)),i)))
            endif
          else
            call mov2to(coor(1,som(next(j),i))
     +                 ,coor(2,som(next(j),i)))
            call lin2to(coor(1,som(next(next(j)),i))
     +                 ,coor(2,som(next(next(j)),i)))
          endif
        enddo
      enddo
      call thick(0.01)
      end
c--------------------------------------------------------------------------
      subroutine drawpt(nbp,xx,yy)
      integer nbp
      real xx(nbp),yy(nbp)
      
      integer i,nbcolo

      call setcol(0.,1.,0.5)
      call drw3tx(0.1,0.,0)
      call inbcol(nbcolo)
c      if(nbcolo.gt.8)then
c        do i=1,nbp
c            call txt2d('.',1,xx(i),yy(i))
c        enddo
c      endif
      call drw3tx(0.5,0.,0)
      end
c-----------------------------------------------------------------
      subroutine initct(nbs,nbe,dim,coor,som,vois,typ,refe,refs,nbp
     +     ,points,poids)
      integer nbs,nbe,nbp,dim
      integer som(dim+1,nbe),vois(dim+1,nbe)
      integer refe(nbe),refs(nbs),typ(nbe)
      real points(dim,nbp),coor(dim,nbs),poids(nbp)
c     in:   nbp,nbs,nbe,coor,som,refe,dim
c     out:  point
      include 'decomp_gros_param.ins'      
      real volumeg,h_local
      external volumeg,h_local
      integer i,k,kk
      real pmin,pmax,vol
      integer nbside,subtyp
      external nbside,subtyp
       
      print*,'nbs=',nbs,' nbe=',nbe,' nbp=',nbp,' dim=',dim
      do i=1,nbp
        do kk=1,dim
          points(kk,i)=0.
        enddo
        do k=1,nbside(typ(i))    ! centre de l'element
          do kk=1,dim
            points(kk,i)=points(kk,i)+coor(kk,som(k,i))
          enddo
        enddo
        do kk=1,dim
          points(kk,i)=points(kk,i)/nbside(typ(i))
        enddo
        vol=volumeg(som(1,i),typ(i),coor,dim,nbs)
        if(vol.le.1.e-8)then
          print*,'WARNING; ELEMENT PLAT i=',i
     +          ,' som=',(som(k,i),k=1,typ(i))
     +          ,' vol=',vol
          vol=1.e-7
        endif
cx        poids(i)=1./abs(vol)
cx        poids(i)=poids(i)**(1./dim)
        poids(i)=1./h_local(som(1,i),typ(i),coor,dim,nbs)
      enddo
      pmin=poids(1)
      pmax=poids(1)
      do i=2,nbp
        pmin=min(pmin,poids(i))
        pmax=max(pmax,poids(i))
      enddo
      print*,'poids calcules  :   pmin=',pmin,' pmax',pmax
      print*,'poids normalises:   pmin=1.   pmax',pmax/pmin
      do i=1,nbp
cx        poids(i)=(poids(i)/pmin)       ! ---> poids(*) > 1
cx        poids(i)=(poids(i)/pmax)     ! ---> poids(*) < 1
      enddo
      end
c--------------------------------------------------------------------------
      real function h_local(som,typ,coor,dimm,nbs)
      integer dimm,nbs,som(dimm+1),typ
      real coor(dimm,nbs)
      
      include 'decomp_gros_param.ins'
      integer i,k
      integer na
      integer ar2(2,3)
      integer ar3(2,6)
      real long,lmoy
      data ar2/1,2, 2,3, 3,1/
      data ar3/1,2, 1,3, 1,4, 2,3, 2,4, 3,4/

      if(typ.eq.triangle)then
        na=3
      else
        na=6
      endif
      h_local=0.
      lmoy=0.
      do i=1,na
        long=0.
        if(typ.eq.triangle)then
          do k=1,dimm
            long=long+(coor(k,som(ar2(1,i)))-coor(k,som(ar2(2,i))))**2
          enddo
        else
          do k=1,dimm
            long=long+(coor(k,som(ar3(1,i)))-coor(k,som(ar3(2,i))))**2
          enddo
        endif
        lmoy=lmoy+sqrt(long)
      enddo
      h_local=lmoy/na
      end
c--------------------------------------------------------------------------
      real function volumeg(som,typ,coor,dimm,nbs)
      integer dimm,nbs,som(dimm+1),typ
      real coor(dimm,nbs)
      real prdmxt
      external prdmxt
             
      include 'decomp_gros_param.ins'
      real v1(3),v2(3),v3(3),vol
      integer k

      do k=1,dimm
        v1(k)=coor(k,som(2))-coor(k,som(1))
        v2(k)=coor(k,som(3))-coor(k,som(1))
      enddo
      if(dimm.eq.2)then
        volumeg=(v1(1)*v2(2)-v2(1)*v1(2))/2.
      elseif(typ.eq.triangle)then
        call prdvct(v1,v2,v3)
        volumeg=sqrt(v3(1)**2+v3(2)**2+v3(3)**2)/2.
      else
        do k=1,dimm
          v3(k)=coor(k,som(4))-coor(k,som(1))
        enddo
        volumeg=prdmxt(v3,v1,v2)/6.
      endif
      end
c--------------------------------------------------------------------------
      real function surfacet(som,typ,coor,dim,nbs,f)
      integer dim,nbs,f,som(dim+1),typ
      real coor(dim,nbs)
             
      include 'decomp_gros_param.ins'
      real v1(3),v2(3),v(3)
      integer k
      integer fs(3,4,4)
c     sommets des faces selon le typ
      data    fs/ 1,2,0    ! typ=1  rien
     +           ,0,0,0
     +           ,0,0,0
     +           ,0,0,0
c
     +           ,1,2,0    ! typ=2  segment
     +           ,0,0,0
     +           ,0,0,0
     +           ,0,0,0
c
     +           ,2,3,0    ! typ=3   triangle
     +           ,3,1,0
     +           ,1,2,0
     +           ,0,0,0
c
     +           ,4,3,2    ! typ=4   tetra
     +           ,1,3,4
     +           ,4,2,1
     +           ,1,2,3/    

      do k=1,dim
        v1(k)=coor(k,som(fs(2,f,typ)))-coor(k,som(fs(1,f,typ)))
      enddo
      if(dim.eq.2)then
        surfacet=v1(1)**2+v1(2)**2
        surfacet=sqrt(surfacet)
      elseif(typ.eq.triangle)then
        surfacet=v1(1)**2+v1(2)**2+v1(3)**2
        surfacet=sqrt(surfacet)
      else
        do k=1,dim
          v2(k)=coor(k,som(fs(3,f,typ)))-coor(k,som(fs(1,f,typ)))
        enddo
        call prdvct(v1,v2,v)
        surfacet=v(1)**2+v(2)**2+v(3)**2
        surfacet=sqrt(surfacet)/2.
      endif
      end
c--------------------------------------------------------------------------
      subroutine cutsdm(dim,nbs,nbe,coor,som,vois,typ,refe,refs,reff
     +      ,nu_inits,nu_inite
     +      ,nbsdm,sdm_nbs,sdm_nbe,sdm_coor,sdm_som,sdm_vois,sdm_typ
     +      ,sdm_refs,sdm_refe,sdm_reff,sdm_nu
     +      ,sdm_nu_inite,sdm_nu_inits)
      include 'decomp_gros_param.ins'      
      integer nbs,nbe,dim,nbsdm
      integer som(dim+1,nbe),vois(dim+1,nbe),typ(nbe)
      integer refe(nbe),refs(nbs),reff(2,nbe)
      integer nu_inits(nbs),nu_inite(nbe)
      real    coor(dim,nbs)
      integer sdm_nbs(mxsdm)  ! nombres de sommets
      integer sdm_nbe(mxsdm)  ! nombres d'elements
      integer sdm_coor(mxsdm) ! adresses des coor
      integer sdm_som(mxsdm)  ! adresses des elements
      integer sdm_vois(mxsdm) ! adresses des voisins dans le sdm
      integer sdm_typ(mxsdm)  ! types des elements
      integer sdm_refs(mxsdm) ! adresses des refs
      integer sdm_refe(mxsdm) ! adresses des refe
      integer sdm_reff(mxsdm) ! adresses des ref aretes + faces
      integer sdm_nu(mxsdm)   ! numeros des sdm
      integer sdm_nu_inite(mxsdm) ! numeros initiaux des elements
      integer sdm_nu_inits(mxsdm) ! numeros initiaux des sommets
c     in:  dim,nbs,nbe,coor,som,vois,refe,refs,nu_inits,nu_inite
c     out:,nbsdm,sdm_nbs,sdm_nbe,sdm_coor,sdm_som,sdm_vois
c         ,sdm_refs,sdm_refe,sdm_nu,sdm_nu_inite,sdm_nu_inits
         
       
      integer nbside,subtyp
      external nbside,subtyp
      integer  dichoi
      external dichoi
      integer i,j,k,kk,ik,flage,flags,nu
      integer nhcod,hcod,arets,ns,nbsides
      logical separe

      call nb_sdm(nbsdm,refe,nbe,sdm_nu)
      print*,'Il y a ',nbsdm,' sous domaines'
      print*,'sdm_nu=',(sdm_nu(j),j=1,nbsdm)
      separe=.false.
      if(nbsdm.gt.1)then
        print*,'0 = Les clusters appartiennent strictement a un seul'
     +      ,' sous domaine'
        print*,'1 = Les clusters peuvent etre a cheval sur plusieurs'
     +      ,' sous domaines'
        i=0
        call rintg('Que choisisez vous?',i,0,1)
        separe= i.eq.0
      endif
      nbsides=nbside(typ(1))
      if(.not.separe)then  ! on ne separe pas les sous domaines
        nbsdm=1
        sdm_nbe(1)=nbe
        sdm_nbs(1)=nbs
        call aldyalc(m,(dim+1)*sdm_nbe(1),sdm_som(1),'cut sdm som')
        call aldyalc(m,(dim+1)*sdm_nbe(1),sdm_vois(1),'cut sdm vois')
        call aldyalc(m,sdm_nbe(1),sdm_refe(1),'cut sdm refe')
        call aldyalc(m,sdm_nbe(1),sdm_nu_inite(1),'cut sdm nu inite')
        call aldyalc(m,sdm_nbe(1),sdm_typ(1),'cut sdm typ')
        call aldyalc(m,2*sdm_nbe(1),sdm_reff(1),'cut sdm reff')
        call aldyalc(m,(dim)*sdm_nbs(1),sdm_coor(1),'cut sdm coor')
        call aldyalc(m,sdm_nbs(1),sdm_refs(1),'cut sdm refs')
        call aldyalc(m,sdm_nbs(1),sdm_nu_inits(1),'cut sdm nu inits')
        do i=1,nbe
          call copye(dim,som(1,i),m(sdm_som(1)),i,sdm_nbe(1))
          call copye(dim,vois(1,i),m(sdm_vois(1)),i,sdm_nbe(1))
          m(sdm_refe(1)+i-1)=refe(i)
          m(sdm_nu_inite(1)+i-1)=nu_inite(i)
          m(sdm_typ(1)+i-1)=typ(i)
          do j=1,2
            m(sdm_reff(1)+2*(i-1)+j-1) =reff(j,i)
          enddo
        enddo
        do i=1,nbs
          call copys(dim,coor(1,i),xm(sdm_coor(1)),i,sdm_nbs(1))
          m(sdm_refs(1)+i-1)=refs(i)
          m(sdm_nu_inits(1)+i-1)=nu_inits(i)
        enddo
        return
      endif


c     separation des sous domaines
      do i=1,nbsdm
        sdm_nbe(i)=0
        sdm_nbs(i)=0
      enddo
      call aldyalc(m,nbe,flage,'cut sdm flage')
      do i=1,nbe
        m(flage+i-1)=0
      enddo
      do i=1,nbe
        kk=dichoi(sdm_nu,nbsdm,refe(i)) ! recherche refe(i) dans sdm_nu 
        sdm_nbe(kk)=sdm_nbe(kk)+1 ! nombre d'elements par sdm 
        m(flage+i-1)=sdm_nbe(kk)  ! adresse de l'element dans son sdm
      enddo
      do i=1,nbsdm
        call aldyalc(m,(dim+1)*sdm_nbe(i),sdm_som(i),'cut sdm som')
        call aldyalc(m,(dim+1)*sdm_nbe(i),sdm_vois(i),'cut sdm vois')
        call aldyalc(m,sdm_nbe(i),sdm_refe(i),'cut sdm refe')
        call aldyalc(m,sdm_nbe(i),sdm_nu_inite(i),'cut sdm nu inite')
        call aldyalc(m,sdm_nbe(i),sdm_typ(i),'cut sdm typ')
        call aldyalc(m,2*sdm_nbe(i),sdm_reff(i),'cut sdm reff')
        print*,i,' sdm_nu=',sdm_nu(i),' sdm_nbe=',sdm_nbe(i)
      enddo
      do i=1,nbe   ! on copie les elements dans les sdm
        kk=dichoi(sdm_nu,nbsdm,refe(i)) ! recherche refe(i) dans sdm_nu 
        k=m(flage+i-1)     ! adresse de l'element dans son sdm
        call copye(dim,som(1,i),m(sdm_som(kk)),k,sdm_nbe(kk))
        m(sdm_refe(kk)+k-1)=refe(i)
        m(sdm_nu_inite(kk)+k-1)=nu_inite(i)
        m(sdm_typ(kk)+k-1)=typ(i)
        do j=1,2
          m(sdm_reff(kk)+2*(k-1)+j-1) =reff(j,i)
        enddo
      enddo
      call aldydl(m,flage)

      do nu=1,nbsdm
        call aldyalc(m,nbs,flags,'cut sdm flags')
        do i=1,nbs
          m(flags+i-1)=0
        enddo
        do i=1,nbe
          if(refe(i).eq.sdm_nu(nu))then
            do j=1,nbsides
              if(m(flags+som(j,i)-1).eq.0)then
                sdm_nbs(nu)=sdm_nbs(nu)+1   ! nombre de sommets par sdm
                m(flags+som(j,i)-1)=sdm_nbs(nu) ! adresse du sommet dans son sdm
               endif
            enddo
          endif
        enddo
        print*,nu,' sdm_nu=',sdm_nu(nu),' sdm_nbe=',sdm_nbe(nu)
     +        ,' sdm_nbs=',sdm_nbs(nu)
        call aldyalc(m,(dim)*sdm_nbs(nu),sdm_coor(nu),'cut sdm coor')
        call aldyalc(m,sdm_nbs(nu),sdm_refs(nu),'cut sdm refs')
        call aldyalc(m,sdm_nbs(nu),sdm_nu_inits(nu),'cut sdm inits')
        do i=1,nbe   ! on copie les sommets dans les sdm
          if(refe(i).eq.sdm_nu(nu))then
            do j=1,nbsides
              ik=m(flags+som(j,i)-1) ! adresse du sommet dans son sdm
              call copys(dim,coor(1,som(j,i)),xm(sdm_coor(nu)),ik
     +                                             ,sdm_nbs(nu))
              m(sdm_refs(nu)+ik-1)=refs(som(j,i))
              m(sdm_nu_inits(nu)+ik-1)=nu_inits(som(j,i))
            enddo
          endif
        enddo
c       update les adresses de sdm_som
        call changsom( m(sdm_som(nu)),m(sdm_typ(nu)),m(flags),dim
     +                ,sdm_nbe(nu),sdm_nbs(nu),nbs)
        call aldydl(m,flags)
      enddo

      do i=1,nbsdm    ! refait les voisins pour chaque sdm
        if(dim.eq.2)then
          ns=3
        else
          ns=4
        endif
        nhcod=sdm_nbe(i)
        call aldyalc(m,nhcod,hcod,'cut sdm hcod')       ! hcode 
        call aldyalc(m,ns*sdm_nbe(i),arets,'cut sdm arets')  ! tableau de travail
        call qnu_vois(ns,sdm_nbe(i),m(sdm_typ(i)),m(sdm_som(i))
     +     ,m(sdm_vois(i)),m(sdm_refe(i)),nhcod,m(hcod),m(arets)
     +     ,xm(sdm_coor(i)),sdm_nbs(i),dim)
        call aldydl(m,hcod)
        call aldydl(m,arets)
      enddo
      end
c--------------------------------------------------------------------------
      subroutine changsom(som,typ,flags,dim,nbe,nbs,nbsf)
      integer dim,nbe,nbs,nbsf
      integer som(dim+1,nbe),flags(nbsf),typ(nbe)
      integer nbside,subtyp
      external nbside,subtyp
            
      integer i,j,k,kk

      do i=1,nbe
        do j=1,nbside(typ(i))
          som(j,i)=flags(som(j,i))
          if(som(j,i).gt.nbs)then
            print*,'changsom ERREUR  nbe=',nbe,' nbs=',nbs,' nbsf=',nbsf
            do k=1,nbe
              print*,'som=',(som(kk,k),kk=1,nbside(typ(i)))
            enddo
            do k=1,nbsf
              print*,'flags=',flags(k)
            enddo
            stop
          endif
        enddo
      enddo
      end
c--------------------------------------------------------------------------
      subroutine copye(dim,som,sdm_som,n,sdm_nbe)
      integer dim,sdm_nbe,n
      integer som(dim+1),sdm_som(dim+1,sdm_nbe)
        
      integer i
      do i=1,dim+1
        sdm_som(i,n)=som(i)
      enddo
      end
c--------------------------------------------------------------------------
      subroutine copys(dim,coor,sdm_coor,n,sdm_nbs)
      integer dim,sdm_nbs,n
      real coor(dim),sdm_coor(dim,sdm_nbs)

      integer i
      do i=1,dim
        sdm_coor(i,n)=coor(i)
      enddo
      end
c--------------------------------------------------------------------------
ccxx      subroutine resolv(nbs,nbe,dim,coor,som,vois,refe,refs
ccxx     +      ,cluster,nbelm,nbcluster)
ccxx      integer nbs,nbe,dim,nbcluster
ccxx      integer som(dim+1,nbe),vois(dim+1,nbe)
ccxx      integer refe(nbe),refs(nbs),nbelm(nbcluster)
ccxx      real coor(dim,nbs)
ccxx      integer cluster
ccxxc     cree le tableau cluster pour les elements
ccxx      include 'decomp_gros_param.ins'      
ccxx        
ccxx      integer i,j,k,l,v,cluster1
ccxx      integer appart(4),appart1(4)
ccxx      logical pb
ccxx
ccxx
ccxx      call aldyal(m,nbe,cluster1)
ccxx      do i=1,nbe
ccxx         m(cluster1+i-1)=0
ccxx      enddo
ccxx1     continue
ccxx      pb=.false.
ccxx      do i=1,nbe
ccxx        if(m(cluster1+i-1).eq.0)then
ccxx          do k=1,dim+1
ccxx            appart(k)=m(cluster+ som(k,i)-1)
ccxx            appart1(k)=appart(k)
ccxx          enddo
ccxx          call heapi(appart1,dim+1)
ccxxc         on compte les differents cluster des sommets de l'element
ccxx          j=dim+1
ccxx          call compress(appart,j)
ccxx          if(j.eq.1)then
ccxx            m(cluster1+i-1)=appart(1)  ! appartiennent tous au meme cluster
ccxx            nbelm(m(cluster1+i-1))=nbelm(m(cluster1+i-1)) +1
ccxx          elseif(j.eq.2)then
ccxx            if(dim.eq.2)then
ccxx              if(appart1(1).eq.appart1(2))then
ccxx                m(cluster1+i-1)=appart(1) 
ccxx              else
ccxx                m(cluster1+i-1)=appart(2) 
ccxx              endif
ccxx            else
ccxx              if(appart1(1).eq.appart1(2)
ccxx     +      .and.appart1(2).eq.appart1(3))then
ccxx                m(cluster1+i-1)=appart(1) 
ccxx              elseif(appart1(2).eq.appart(2)
ccxx     +          .and.appart1(3).eq.appart1(4))then
ccxx                m(cluster1+i-1)=appart(2) 
ccxx              else
ccxx                l=0
ccxx                do k=1,dim+1
ccxx                  v=abs(vois(k,i))
ccxx                  if(v.ne.0)then
ccxx                    if(m(cluster1+v-1).ne.0)then
ccxx                      l=l+1
ccxx                      m(cluster1+i-1)=m(cluster1+v-1)
ccxx                    endif
ccxx                  endif
ccxx                enddo
ccxx                if(l.eq.0)pb=.true.
ccxx              endif
ccxx            endif
ccxx          elseif(dim.eq.3.and.j.eq.3)then
ccxx            do k=1,dim
ccxx              if(appart1(k).eq.appart1(k+1))then
ccxx                l=l+1
ccxx                m(cluster1+i-1)=appart1(k)
ccxx              endif
ccxx            enddo
ccxx            if(l.eq.0)pb=.true.
ccxx          else
ccxx            l=0
ccxx            do k=1,dim+1
ccxx              v=abs(vois(k,i))
ccxx              if(v.ne.0)then
ccxx                if(m(cluster1+v-1).ne.0)then
ccxx                  l=l+1
ccxx                  m(cluster1+i-1)=m(cluster1+v-1)
ccxx                endif
ccxx              endif
ccxx            enddo
ccxx            if(l.eq.0)pb=.true.
ccxx          endif
ccxx        endif
ccxx      enddo
ccxx      if(pb)goto 1
ccxx      
ccxx2     continue
ccxx      do i=1,nbcluster
ccxx        nbelm(i)=0
ccxx      enddo
ccxx      do i=1,nbe
ccxx        k=m(cluster1+i-1)
ccxx        if(k.lt.1.or.k.gt.nbcluster)then
ccxx          print*,'ERREUR RESOLV k=',k,' nbcluster=',nbcluster,' i=',i
ccxx        endif
ccxx        nbelm(k)=nbelm(k)+1
ccxx      enddo
ccxx      do l=1,nbcluster
ccxx        if(nbelm(l).eq.0)then
ccxx          do i=1,nbe
ccxx            do k=1,dim+1
ccxx              if(m(cluster+ som(k,i)-1).eq.l)then
ccxx                m(cluster1+i-1)=l
ccxx                goto 2
ccxx              endif
ccxx            enddo
ccxx          enddo 
ccxx        endif
ccxx      enddo
ccxx
ccxx      call aldydl(m,cluster)
ccxx      cluster=cluster1
ccxx      do i=1,nbcluster
ccxx        print*,'resolv:  cluster',i,' nbelm=',nbelm(i)
ccxx      enddo
ccxx      end
c--------------------------------------------------------------------------
      subroutine defvoir(coor,nbs,xmin,ymin,xmax,ymax)
      integer nbs
      real coor(2,nbs),xmin,ymin,xmax,ymax
      include 'decomp_gros_param.ins'      

      real dx,dy
      real fi(4),fo(4),f(4)
      integer i

      call szscrn(fi(1),fi(2),fi(3),fi(4))
      xmin=infini
      ymin=infini
      xmax=-infini
      ymax=-infini
c      print*,'DEFVOIR nbs=',nbs
      do i=1,nbs
        xmin=min(xmin,coor(1,i))
        xmax=max(xmax,coor(1,i))
        ymin=min(ymin,coor(2,i))
        ymax=max(ymax,coor(2,i))
      enddo
      dx=xmax-xmin
      dy=ymax-ymin
      xmin=xmin-dx/20.
      xmax=xmax+dx/20.
      ymin=ymin-dy/20.
      ymax=ymax+dy/20.
      call masqu2(xmin,xmax,ymin,ymax)
      fo(1)=xmin
      fo(2)=xmax
      fo(3)=ymin
      fo(4)=ymax
      call qfen(fo,fi,f)
      call fentr2(f(1),f(2),f(3),f(4))
      call szscrn(xmin,xmax,ymin,ymax)
      end
c--------------------------------------------------------------------------
      subroutine drawhull(xx,yy,hull,points
     +    ,dim,cluster,nbp,adelm,nbelm,dpelm,nbcluster)
      integer nbp,nbcluster,dim
      real xx(nbp),yy(nbp)  ! tableau travail pour hull
      integer adelm(nbcluster),nbelm(nbcluster)
      integer dpelm(nbcluster)
      integer cluster(nbp)
      integer hull(nbp)
      real points(dim,nbp)

      include 'decomp_gros_param.ins'
      integer i,j,k,l,work1,criter,nbhull

      if(dim.eq.3)return

      do i=1,nbcluster
        dpelm(i)=0
      enddo
      adelm(1)=1
      do i=2,nbcluster
        adelm(i)=adelm(i-1)+nbelm(i-1)
      enddo
c
      do i=1,nbp
        xx(i)=infini
        yy(i)=infini
      enddo
      do i=1,nbp    ! fabrique nuage de points appartenant a un cluster
          k=cluster(i)
          l=adelm(k)+dpelm(k)
c          print*,i,' cluster=',k,' adelm=',adelm(k),' dpelm=',dpelm(k)
c     +             ,' nbelm=',nbelm(k),' l=',l
          xx(l)=points(1,i)
          yy(l)=points(2,i)
          dpelm(k)=dpelm(k)+1
      enddo
      call drw3tx(0.5,0.,0)
      call drawpt(nbp,xx,yy) ! trace des points
      call draw3(1)
      call setcol(1.,1.,0.)
      do i=1,nbcluster    ! pour touts les clusters
c        print*,'  cluster local',i
c       +        ,' nombre d''elements=',nbelm(i)
        k=adelm(i)
        call aldyalc(m,nbelm(i),work1,'draw hull work1')      ! tableau de travail 1 
        call aldyalc(m,2*nbelm(i),criter,'draw hull criter')   ! tableau de travail 1 
        call cxhull(xx(k),yy(k),xm(criter),xm(work1),nbelm(i)
     +               ,hull,nbhull)
        call aldydl(m,work1)
        call aldydl(m,criter)
        call draw3(0)
        call thick(0.6)
        call mov2to( xx(k+hull(1)-1) , yy(k+hull(1)-1) )
        do j=2,nbhull
          l=k+hull(j)-1
          call lin2to( xx(l),yy(l) )
        enddo
        call lin2to( xx(k+hull(1)-1) , yy(k+hull(1)-1) )
        call thick(0.01)
      enddo
      call draw3(0)
      end
c--------------------------------------------------------------------------
      subroutine compress(tas,nba)
      integer nba,tas(nba)

      integer i,k
                 
      if(nba.le.1)return
      call heapi(tas,nba)
      k=0   
      do i=2,nba
       tas(i-k)=tas(i)
       if(tas(i-k-1).eq.tas(i-k))then
          k=k+1
       endif
      enddo
      nba=nba-k
      end
c--------------------------------------------------------------------------
      subroutine compres0(tas,nba)
      integer nba,tas(nba)

      integer i,k
                 
      if(nba.le.0)return
      if(nba.eq.1)then
        if(tas(1).eq.0)nba=0
        return
      endif
      call heapi(tas,nba)
      k=0   
      do i=2,nba
        if(tas(i-k-1).eq.0)then
          k=k+1
          tas(i-k)=tas(i)
        else
          tas(i-k)=tas(i)
          if(tas(i-k-1).eq.tas(i-k))then
            k=k+1
          endif
        endif
      enddo
      nba=nba-k
      end
c------------------------------------------------------------------------
      subroutine nnuees1(points,n,dim,bary,nbelm,nbcluster
     +    ,cluster,poids
     +    ,clu_vois,nbclu_vois,som,vois,typ,nbessais,maxiter,pbnuees)
      integer n,nbcluster,dim,nbessais,maxiter
      integer cluster(n),nbelm(nbcluster)
      real points(dim,n),bary(dim,nbcluster)
      real poids(n)
      integer clu_vois(nbcluster,nbcluster),nbclu_vois(nbcluster)
      integer som(dim+1,n),vois(dim+1,n),typ(n)
      logical pbnuees
c    
c     en entree n points x,y,z 
c               et nbcluster barycentres initiaux bary(dim,*)
c     en sortie les nbcluster barycentres trouves  bary(dim,*)
c        cluster(i) pointe sur le cluster auquel 
c                le point point(dim,i) appartient
              
      include 'decomp_gros_param.ins'
       
      integer nbside,subtyp
      external nbside,subtyp
c     ancient barycentre
      real old_bary(3,mxcluster)
      real weight(mxcluster)
      real old_weight(mxcluster)
      real d,dmin,d2,wmoy,rap,rapold
      real dmax,rdepl
      integer i,j,k,kk,l,mm,nbiter,im,iclas,ii
      integer nmi,nma,nbsides,nmoy
      real extrm(2,3),delta,taille,taillemin
c     cluster vvide
      logical vvide
      real coefi,scoef(mxcluster)
      real prop ! pour tenir les poids en compte progressivement

      print*,'                     nuees maxiter=',maxiter
      pbnuees=.false.
      if(nbcluster.gt.mxcluster)then
        print*,' NUEES: LE NOMBRE DE CLUSTERS DEMANDE EST TROP GRAND'
        print*,'   ',nbcluster,' >',mxcluster
        pbnuees=.true.
        return
      elseif(n.le.nbcluster)then
        print*,nbcluster,'CLUSTERS SONT DEMANDES, ET ON A SEULEMENT'
     +        ,n,' SIMPLEXES ?'
        do i=1,n
          do kk=1,dim
            bary(kk,i)=points(kk,i)
          enddo
          cluster(i)=i
        enddo
        do i=n+1,nbcluster
          do kk=1,dim
            bary(kk,i)=0.
          enddo
          cluster(i)=0
        enddo
        pbnuees=.true.
        return
      endif
      nbsides=nbside(typ(1))

      do kk=1,dim
        extrm(1,kk)=infini
        extrm(2,kk)=-infini
      enddo
      do i=1,n
        do kk=1,dim
          extrm(1,kk)=min(extrm(1,kk),points(kk,i))
          extrm(2,kk)=max(extrm(2,kk),points(kk,i))
        enddo
      enddo
      nmoy=float(n)/nbcluster   ! nombre moyen d'elements par cluster
      taille=0.
      taillemin=1.e+30
      do kk=1,dim
        taille=max(taille,extrm(2,kk)-extrm(1,kk))
        taillemin=min(taille,extrm(2,kk)-extrm(1,kk))
      enddo
      print*,'encombrement maximum de l''objet=',taille
      print*,'encombrement minimum de l''objet=',taillemin
      delta=(1/64.)*taille/(float(nbcluster)**(1./dim)) ! deplacement minimum des clusters
      print*,'deplacement mini des clusters:',delta
      delta=min(delta,taillemin/(float(nbcluster)**(1./dim)) )
      print*,'deplacement minimum des clusters: delta=',delta

c     calcul des barycentres
      call qnubary(points,n,dim,bary,poids,nbelm,nbcluster
     +          ,cluster)
c     init des ancients barycentres
      wmoy=1.
      do k=1,nbcluster
        weight(k)=0.
        nbelm(k)=0       ! nombre d'elements par cluster
      enddo
      do i=1,n
        L=cluster(i)     ! init (l,dmin) sur son ancien cluster
        weight(L)=weight(L)+poids(i)
        nbelm(L)=nbelm(L)+1
      enddo
      do k=1,nbcluster
        if(nbelm(k).gt.0)then
          weight(k)=weight(k)/nbelm(k) 
        else
          weight(k)=1.
        endif
      enddo

c      print*,'nombre de cluster initialises:',nbcluster
c     grande boucle d'iteration
      prop=0.1  ! facteur de progressivite du poids des points  (1= pas de progressivitee)
      prop=1.  ! facteur de progressivite du poids des points  (1= pas de progressivitee)
      vvide=.false.
      nbiter=0
      rapold=n
9999  continue
      nbiter=nbiter+1
      print*,'*************************** iteration: ',nbiter
     +      ,' prop=',prop
      do k=1,nbcluster
        do kk=1,dim
          old_bary(kk,k)=bary(kk,k)
        enddo
        old_weight(k)=weight(k)
        if(old_weight(k).eq.0.)old_weight(k)=1.
      enddo
c     calcul des clusters voisins des clusters
      do i=1,nbcluster
        do j=1,nbcluster
          clu_vois(j,i)=0
        enddo
      enddo
      do i=1,n
        if(cluster(i).ne.0)then
         do k=1,nbsides
          j=abs(vois(k,i))
          if(j.ne.0)then
            if(cluster(j).ne.0)then
             if(cluster(i).ne.cluster(j))then
              clu_vois(cluster(j),cluster(i))=cluster(j) ! cluster(j) voisin de cluster(i)
             endif
            endif
          endif
         enddo
        endif
      enddo
c      do i=1,nbcluster
c        print*,'      cluster',i,' voisins1:'
c     +         ,(clu_vois(k,i),k=1,nbclu_vois(i))
c      enddo
      if(nbessais.le.1.and.nbiter.le.3.or.vvide)then
c       union des voisins du premier niveau --> 2iem niveau de voisinage
        do i=1,nbcluster                                ! pour tout les clusters
          do j=1,nbcluster                              ! pour les voisin du cluster i
            if(clu_vois(j,i).gt.0)then                  ! j est un voisin du cluster i
              do k=1,nbcluster                          ! pour les voisins du cluster j
                if(clu_vois(k,j).gt.0)then              ! k est un voisin du cluster j
                  if(clu_vois(k,i).eq.0.and.k.ne.i)then ! si il n'y avait rien
                    clu_vois(k,i)=-clu_vois(k,j)        ! on met k comme voisin 2iem ordre du cluster i
                  endif
                endif
              enddo
            endif
          enddo
        enddo
      endif
      vvide=.false.
      do i=1,nbcluster
        nbclu_vois(i)=nbcluster
        call compres0(clu_vois(1,i),nbclu_vois(i))
c        print*,'      cluster',i,' voisins:'
c     +         ,(clu_vois(k,i),k=1,nbclu_vois(i))
      enddo
c     raz des nouveaux barycentres
      nmi=nbelm(1)
      nma=nbelm(1)
      do i=1,nbcluster
        do kk=1,dim
          bary(kk,i)=0.
        enddo
        nmi=min(nmi,nbelm(i))
        nma=max(nma,nbelm(i))
        nbelm(i)=0            ! nombre d'elements par cluster
        weight(i)=0.          ! poids des clusters
      enddo
      if(nmi.gt.0)then
        rap=2.*(nma-nmi)/float(nmi+nma)
        print*,'  Erreur equilibrage:'
     +        ,100.*rap,'%',' min=',nmi,' max=',nma
        rap=nma/float(nmi)
        print*,'   Rapport:',rap
      endif
      do i=1,n
        L=cluster(i)     ! init (l,dmin) sur son ancien cluster
        if(l.ne.0)then   ! si il y a un cluster d'affecte a ce point
          dmin=0.
          do kk=1,dim     ! distance point/barycentre
            dmin=dmin+(points(kk,i)-old_bary(kk,L))**2  ! distance du point au barycentre
          enddo
          dmin=dmin*old_weight(L)*poids(i)  ! ponderation par le poids du barycentre
c         pour tous les cluster voisins
         do ii=1,nbclu_vois(cluster(i))   ! clusters voisins de cluster(i) a considerer
          k=abs(clu_vois(ii,cluster(i))) ! cluster voisin a l'ordre 1 et 2
          if(k.ne.0)then   ! le cluster voisin existe
            d2=0.
            do kk=1,dim
              d2=d2+(points(kk,i)-old_bary(kk,k))**2  ! distance du point au barycentre
            enddo
            d2=d2*old_weight(k)*poids(i)   ! ponderation par le poids du barycentre
            if(d2.le.dmin)then
              l=k
              dmin=d2
            endif
          endif
         enddo
        else    ! pas de cluster d'affecte a ce point
          dmin=1.e+30
          do ii=1,nbcluster
            d2=0.
            do kk=1,dim
              d2=d2+(points(kk,i)-old_bary(kk,ii))**2  ! distance du point au barycentre
            enddo
            d2=d2*old_weight(ii)*poids(i)   ! ponderation par le poids du barycentre
            if(d2.le.dmin)then
              l=ii
              dmin=d2
            endif
          enddo
        endif
        cluster(i)=L  ! affect le point i au cluster l  ( le plus proche)
        do kk=1,dim
          bary(kk,L)=bary(kk,L)+points(kk,i)   ! barycentre 
        enddo
        nbelm(L)=nbelm(L)+1
        weight(L)=weight(L)+poids(i)     ! somme des ponderations pour le cluster
      enddo



cxc      print*,'pour tous les points de l''image:'
cx      do 205 i=1,n
cx        dmin=infini
cx        l=0
cxc       pour tous les ancients barycentres des clusters
cx        do k=1,nbcluster
cx          d2=0.
cx          do kk=1,dim
cx            d2=d2+(points(kk,i)-old_bary(kk,k))**2  ! distance du point au barycentre
cx          enddo
cx          d=sqrt(d2)*weight(k) 
cx          if(d.lt.dmin)then
cx            l=k
cx            dmin=d
cx          endif
cx        enddo
cxc       on affect le point au cluster l des nouveaux cluster
cxc                           ( le plus proche)
cxc       le ieme point de l'image index les points par l
cx        cluster(i)=l
cxcx        coefi=(mxiter+nbiter*poids(i)-nbiter)/mxiter
cxcx        coefi=1.+(poids(i)-1.)*(nbiter/float(mxiter))
cx        coefi=1.+(poids(i)-1.)*prop ! ponderation du point
cx        scoef(l)=scoef(l)+coefi     ! somme des ponderations pour le cluster
cx        do kk=1,dim
cx          bary(kk,l)=bary(kk,l)+points(kk,i)*coefi
cx        enddo
cx        nbelm(l)=nbelm(l)+1
cx205   continue

c
      print*,'calcul des nouveaux barycentres nmoy=',nmoy,' dim=',dim
      do k=1,nbcluster
        if(nbelm(k).ne.0)then
          do kk=1,dim
            bary(kk,k)=bary(kk,k)/nbelm(k)
          enddo
          weight(k)= weight(k)/nbelm(k)        ! poids moyen du cluster
        endif
      enddo
c
c      print*,'teste si cluster vide?'
      do k=1,nbcluster
        if(nbelm(k).eq.0)then
          pbnuees=.true.
7         continue
c         k est un cluster vide
          vvide=.true.
c         on choisi le cluster de plus grand nombre d'elements
          im=0
          l=1
          do  mm=1,nbcluster
            if(nbelm(mm).ge.im)then
              l=mm
              im=nbelm(l)
            endif
          enddo
          if(im.le.2)then
c            on ne peut couper le cluster
             do kk=1,dim
               bary(kk,k)=0.
             enddo
             vvide=.false.
             print*,'    cluster vide ',k
             goto 6
          endif
          print*,' cluster vide ',k,' :on coupe en deux le cluster ',l
     &   ,' ayant ',nbelm(l),' elements'
c         on affect a k et l 2 points distincts de l
          nbelm(L)=nbelm(L)/2
          nbelm(k)=1
cx          weight(L)=wmoy
cx          weight(k)=wmoy
          iclas=0
          do i=1,n
            if(cluster(i).eq.L)then
              if(iclas.eq.0)then
                do kk=1,dim
                  bary(kk,k)=points(kk,i)
                enddo
                cluster(i)=k    ! on met i dans cluster k
                weight(k)=poids(i)
                iclas=iclas+1
              elseif(iclas.eq.1)then
                do kk=1,dim
                  bary(kk,L)=points(kk,i)
                enddo
                cluster(i)=L    ! on met i dans cluster L
                weight(L)=poids(i)
                iclas=iclas+1
              else
                cluster(i)=0    ! i n'appartient a aucun cluster
              endif
              rdepl=0.
              do kk=1,dim
                rdepl=rdepl+(bary(kk,k)-bary(kk,L))**2
              enddo
              rdepl=sqrt(rdepl)
              if(rdepl.gt.4.*delta)then
                 goto 6 ! deplacement assez grand
              else
                iclas=1
              endif
            endif
          enddo
          print*,'    ON N"A PAS PU COUPER LE CLUSTER',l
          nbelm(L)=1
          nbelm(k)=0
cx          weight(L)=wmoy
cx          weight(k)=wmoy
          goto 7
        endif
6       continue
      enddo
c
c      print*,'nouveaux dans anciens'
      dmax=0.
      do 211 k=1,nbcluster
        d=0
        do kk=1,dim
          d=d+(old_bary(kk,k)-bary(kk,k))**2
        enddo
        dmax=max(dmax,d)  ! deplacement maxi des barycentres
cx        do kk=1,dim
cx          old_bary(kk,k)=bary(kk,k)
cx        enddo
211   continue
c
      dmax=sqrt(dmax)
c     iteration suivante
c     teste pour iteration suivante
      if(nbiter.ge.maxiter)then
        print*,'nombre d''iterations maximum atteint'
      elseif((dmax.gt.delta .or. vvide).and.nbiter.lt.maxiter)then
        if(vvide)then
          print*,'il y a eu des clusters vides : on itere'
          prop=0.
        endif
        print*,'deplacement maximum des barycentres;',dmax
     +        ,' > ',delta
        print*,'     soit: ',100*dmax/taille,'% de la taille',taille
cx        prop=min(1.,max(prop,8.*nbiter/float(maxiter)))
        rapold=rap
        goto 9999
      elseif(nbiter.lt.maxiter.and.prop.ne.1.)then
        print*,'itere en prenant les poids en compte entierement'
     +        ,prop
        print*,'deplacement maximum des barycentres;',dmax
     +        ,' > ',delta
        print*,'     soit: ',100*dmax/taille,'% de la taille',taille
        prop=1.
        rapold=rap
        goto 9999
      elseif(dmax.le.delta.and.nbiter.lt.maxiter.and.rap.lt.rapold)then
        print*,'deplacement maximum des barycentres;',dmax
     +        ,' < ',delta
        print*,'     soit: ',100*dmax/taille,'% de la taille',taille
        print*,'MAIS: rapport=',rap,' < rapport old=',rapold
        prop=1.
        rapold=rap
        goto 9999
      endif
      print*,'deplacement maximum des barycentres;',dmax
     +        ,' < ',delta
      print*,'     soit: ',100*dmax/taille,'% de la taille',taille
      print*,' nmoy=',nmoy
      end
c------------------------------------------------------------------------
      subroutine bblocs1(points,n,dim,bary,nbelm,nbcluster
     +          ,cluster,poids)
      integer n,nbcluster,dim
      integer cluster(n),nbelm(nbcluster)
      real points(dim,n),bary(dim,nbcluster),poids(n)
c    
c     en entree n points x,y,z
c               et nbcluster = nombre de cluster desires
c     en sortie les nbcluster clusters trouves  bary(dim,*)
c               cluster(i) pointe sur le cluster auquel 
c                  le point point(dim,i) appartient
c
c           
      include 'decomp_gros_param.ins'
        
      integer precision
      parameter(precision=2**16)
      integer delta,nbbloc
      integer w,histo(0:precision)
      save histo
      integer i,j,k,kk,l,nb,dmax,next
      integer bar(3)
      integer extrm(2,3,mxcluster)
      integer tete(mxcluster)
      real    ext(2,3),xdelta(3),dd
c
c
      call wchars('                         blocs')
c
      if(nbcluster.gt.mxcluster)then
        call wchari(nbcluster,
     +   ' BBLOC: LE NOMBRE DE CLUSTERS DEMANDE EST TROP GRAND')
        return
      elseif(n.le.nbcluster)then
        call wchari(nbcluster,
     +             'clusters sont demandes, et on a seulement')
        call wchari(n,' elements ?')
        do i=1,n
          do kk=1,dim
            bary(kk,i)=points(kk,i)
          enddo
          cluster(i)=i
          nbelm(i)=1
        enddo
        do i=n+1,nbcluster
          do kk=1,dim
            bary(kk,i)=0.
          enddo
          cluster(i)=i
          nbelm(i)=0
        enddo
        return
      endif
c     
c     initialisation du chainage pour bloc 1
      do kk=1,dim
        ext(1,kk)=infini
        ext(2,kk)=-infini
      enddo
      nbbloc=1
      tete(nbbloc)=0
      nbelm(nbbloc)=n
      do i=1,n
        do kk=1,dim
          ext(1,kk)=min(ext(1,kk),points(kk,i))
          ext(2,kk)=max(ext(2,kk),points(kk,i))
        enddo
        cluster(i)=tete(nbbloc)  ! chaine sur la tete
        tete(nbbloc)=i
      enddo
      dd=0.
      do kk=1,dim
        xdelta(kk)=ext(2,kk)-ext(1,kk)
        dd=max(dd,xdelta(kk))
      enddo     
      do kk=1,dim
        extrm(1,kk,nbbloc)=0                           ! min
        extrm(2,kk,nbbloc)=precision*xdelta(kk)/dd     ! max
      enddo

202   continue
      if(nbbloc.lt.nbcluster)then
        i=1
        nb=nbelm(i)
        do j=2,nbbloc
          if(nbelm(j).gt.nb)then  ! le plus gros bloc en nombre d'elements
            nb=nbelm(j)
            i=j          
          endif
        enddo
c       division du bloc  i : le plus grand
c       recherche de la plus grande dimention dmax du bloc i
        dmax=1
        L=extrm(2,1,i)-extrm(1,1,i)
        do kk=2,dim
          delta=extrm(2,kk,i)-extrm(1,kk,i)
          if(delta.gt.L)then
            L=delta
            dmax=kk    ! dmax=indice de la + grande dimention
          endif
        enddo     
c        print*,('kk=',kk,' delta=',extrm(2,kk,i)-extrm(1,kk,i),kk=1,dim)
c        print*,' i=',i,' DMAX=',dmax
c       calcul de l'histogramme de ce bloc
        do k=extrm(1,dmax,i),extrm(2,dmax,i)
          histo(k)=0
        enddo
        j=tete(i)
        do while(j.gt.0)
          kk=precision*(points(dmax,j)-ext(1,dmax))/xdelta(dmax)
          histo(kk)=histo(kk)+1
          j=cluster(j)
        enddo
c       division du bloc suivant l'histogramme
        w=0
        do k=extrm(1,dmax,i),extrm(2,dmax,i)
          if(w.ge.nbelm(i)/2 )then
            goto 5    ! coupe a la moitier de l'histo
          endif
          w=w+histo(k)
        enddo
        print*,'BBLOC1:ERREUR: ON N''ARRIVE PAS A COUPER???'
        stop
5       continue
c        print*,' on coupe en ',k,' qui a varie entre '
c     +         ,extrm(1,dmax,i),' et ',extrm(2,dmax,i)
c       reinitialisation des parametres du bloc divise
        nbbloc=nbbloc+1   ! creation d'un nouveau bloc
        do kk=1,dim
          extrm(1,kk,i)=precision         ! min
          extrm(2,kk,i)=0                 ! max
          extrm(1,kk,nbbloc)=precision    ! min
          extrm(2,kk,nbbloc)=0            ! max
        enddo
c       mise a jour des chainages
c       recompactage des blocs eclates
        j=tete(i)
        tete(i)=0
        nbelm(i)=0
        tete(nbbloc)=0
        nbelm(nbbloc)=0
        do while(j.ne.0)        ! parcour des anciens elements du bloc i
          next=cluster(j)
          do kk=1,dim
            bar(kk)=precision*(points(kk,j)-ext(1,kk))/xdelta(kk)
          enddo
          if(bar(dmax).ge.k)then   ! appartient au bloc nbbloc
            cluster(j)=tete(nbbloc)
            tete(nbbloc)=j
            nbelm(nbbloc)=nbelm(nbbloc)+1
            do kk=1,dim
              extrm(1,kk,nbbloc)=min(extrm(1,kk,nbbloc),bar(kk))
              extrm(2,kk,nbbloc)=max(extrm(2,kk,nbbloc),bar(kk))
            enddo
          else              ! appartient au bloc i
            cluster(j)=tete(i)
            tete(i)=j
            nbelm(i)=nbelm(i)+1
            do kk=1,dim
              extrm(1,kk,i)=min(extrm(1,kk,i),bar(kk))
              extrm(2,kk,i)=max(extrm(2,kk,i),bar(kk))
            enddo
          endif
          j=next
        enddo
c        print*,' i=',i,' nbelm=',nbelm(i)
c        print*,' nbbloc=',nbbloc,' nbelm=',nbelm(nbbloc)
        goto 202
      endif

c     affectation aux barycentres
100   continue
      do i=1,nbcluster
        j=tete(i)
        do while(j.ne.0)
          k=j
          j=cluster(j)
          cluster(k)=i
        enddo
      enddo
c     calcul des barycentres
      call qnubary(points,n,dim,bary,poids,nbelm,nbcluster
     +          ,cluster)
      end
c--------------------------------------------------------------------
      integer function nbside(type)
      integer type

      include 'decomp_gros_param.ins'      

      goto(1,2,3,4,5),type
      print*,'NBSIDE: TYPE INCONNU=',type
      nbside=1
1     continue
      return
2     continue  ! segment
      nbside=2
      return
3     continue  ! triangle
      nbside=3
      return
4     continue  ! tetraedre
      nbside=4
      return
5     continue  ! quadrangle
      nbside=4
      end
c--------------------------------------------------------------------
      integer function subtyp(type)
      integer type

      include 'decomp_gros_param.ins'      

      goto(1,2,3,4,5),type
1     continue
      print*,'SUBTYP: TYPE INCONNU=',type
      subtyp=0
      return
2     continue  ! segment
      subtyp=point
      return
3     continue  ! triangle
      subtyp=segment
      return
4     continue  ! tetraedre
      subtyp=triangle
      return
5     continue  ! quadrangle
      subtyp=segment
      end
c--------------------------------------------------------------------
      subroutine lire_nopo1(nomfic,nbsobj,nbeobj,dimobj,adcoor,adsom
     +        ,advoi,adtyp,adrefs,adrefe,adreff,status)
      character*(*) nomfic
      integer nbsobj,nbeobj,dimobj,adcoor,adsom,advoi,adrefs,adrefe
      integer adreff,adtyp
      integer status
c     lit un objet de type NOPO
c   in:
c      nomfic
c   out:
c     doit mettre a jour:
c       dimobj   = dimension de l'objet ( 2|3 ) 
c       typage   = type des donnees: topologie
c       nbeobj   = nombre d'elements de l'objet 
c       adtyp    = adresse dans M du tableau des types des elements de l'objet
c       adsom    = adresse dans M du tableau des sommets des elements de l'objet
c       advoi    = adresse dans M du tableau des voisins des elements de l'objet
c       adflg    = adresse dans M du tableau des flags des (aretes,faces) tracables de l'objet
c       adorig   = adresse dans M du tableau des elements originaux de l'objet
c       adnume   = adresse dans M du tableau des numeros originaux des elements
c       adrefe   = adresse dans M du tableau des numeros de reference des elements de l'objet
c       adreff   = adresse dans M du tableau des numeros de reference des faces et aretes des elements de l'objet
c       nbsobj   = nombre de points de l'objet 
c       adcoor   = adresse dans M du tableau des coordonnees des points
c       adrefs   = adresse dans M du tableau des references des points
c       adnum    = adresse dans M du tableau des numeros originaux des points
c       extrem(1:2,1:3,pto) = extremas de l'objet
      include 'decomp_gros_param.ins'
c ======================================================================
      integer nfic,ns
      integer adorig,adnume,adflg,adnum
      integer i,j,lnop5,ntacm,niveau,netat,hcod,nhcod,arets
      integer nop2(27),nop5
      logical exst
      character*4 ch4

      dimobj=3
      nbeobj=0
      adtyp = 0
      adsom = 0
      advoi = 0
      adflg = 0
      adorig= 0
      adnume= 0
      adrefe= 0
      adreff= 0
      nbsobj=0
      adcoor=0
      adrefs=0
      adnum=0
      nop5=0
      status=0

      inquire(file=nomfic,exist=exst)
      if(.not. exst)then
        print*,'LIRE NOPO: Fichier inexistant:',nomfic
        status=1
        return
      endif
      nfic=11
      open(nfic,file=nomfic,form='UNFORMATTED',iostat=status)
      print*,'Lecture du fichier NOPO:"',nomfic,'"'
      if(status.ne.0)then
        print*,'LIRE NOPO:ERREUR a l''ouverture du fichier'
        goto 1000
      endif
      rewind(nfic)
      read (nfic,err=1000,end=1000)
      read (nfic,err=1000,end=1000) j,(ch4,i=1,29),niveau,netat,ntacm
      if(ch4.ne.'NOPO') then
        print*,'On n"a pas lu une SD NOPO mais "',ch4,'"'
        goto 1000
      endif
      print *,' nb de tableau associes :',ntacm,niveau
      if(ntacm.gt.0) then
        do 5 i=0,ntacm
          read (nfic,end=1000)
5       continue
      endif
      read (nfic,err=1000,end=1000) j,(nop2(i),i=1,27)
c      do i=1,27
c         print*,i,' nop2(',i,')=',nop2(i)
c      enddo

      dimobj=nop2(1)
      nbeobj=nop2(5)
      nbsobj=nop2(22)
      print*,'dimobj=',dimobj,' nbsobj=',nbsobj,' nbeobj=',nbeobj
      if(dimobj.eq.2)then
        ns=3
        if(nop2(9).ne.0)then
          print*,' rectangles:',nop2(9)
          nbeobj=nbeobj+nop2(9) ! car chaque quadrangle donne 2 triangles 
        endif
      else
        ns=4
        if(nop2(11).ne.0.or.nop2(12).ne.0)then
          print*,'pentaedres:',nop2(11),' hexaedres:',nop2(12)
          print*,'On ne sait lire que des tetraedres'
          goto 1000
        endif
      endif
c           allocation 
      adtyp=0
      adsom=0
      advoi=0
      adflg=0
      adorig=0
      adnume=0
      adrefe=0
      adreff=0
      adcoor=0
      adrefs=0
      adnum=0
      call aldyalc(m,nbeobj,adtyp,'lire nopo typ')          ! types des elements (triangles)
        if(adtyp.le.0)goto 20000  ! types des elements (triangles.le.0)goto 20000
      call aldyalc(m,(dimobj+1)*nbeobj,adsom,'lire nopo adsom')        ! sommets des elements 
        if(adsom.le.0)goto 20000  ! sommets des elements 
      call aldyalc(m,(dimobj+1)*nbeobj,advoi,'lire nopo advoi')        ! voisins 
        if(advoi.le.0)goto 20000  ! voisins 
      call aldyalc(m,nbeobj,adflg,'lire nopo adflg')          ! flag de visibilite des aretes et faces
        if(adflg.le.0)goto 20000  ! flag de visibilite des aretes et faces
      call aldyalc(m,nbeobj,adorig,'lire nopo adorig')         ! elements originaux
        if(adorig.le.0)goto 20000 ! elements originaux
      call aldyalc(m,nbeobj,adnume,'lire nopo adnume')         ! numeros original des elements
        if(adnume.le.0)goto 20000 ! numeros original des elements
      call aldyalc(m,nbeobj,adrefe,'lire nopo adrefe')         ! ref elements 
        if(adrefe.le.0)goto 20000 ! ref faces 
      call aldyalc(m,2*nbeobj,adreff,'lire nopo adreff') ! ref aretes et faces 
        if(adreff.le.0)goto 20000 ! ref aretes et faces 

      call aldyalc(m,dimobj*nbsobj,adcoor,'lire nopo adcoor')      ! coor des points 
        if(adcoor.le.0)goto 20000 ! coor des points 
      call aldyalc(m,nbsobj,adrefs,'lire nopo adrefs')         ! refs points 
        if(adrefs.le.0)goto 20000 ! refs points 
      call aldyalc(m,nbsobj,adnum,'lire nopo adnum')          ! numeros originaux points
        if(adnum.le.0)goto 20000  ! numeros originaux points




      call aldyalc(m,nop2(26),nop5,'lire nopo nop5')      ! tableau de travail 1 
        if(nop5.le.0)goto 20000 ! solution 


      if(nop2(25).gt.0) read (nfic,end=1000)
      read (nfic) j,(xm(adcoor+i-1),i=1,dimobj*nbsobj)
      print *,'fin lecture nopo4 (coor)'
      read (nfic,err=1000,end=1000) lnop5,(m(nop5+i-1),i=1,lnop5)
      print*,'lnop5=',lnop5
      call mk_nopo1(m(nop5),lnop5,nop2
     + ,nbsobj,nbeobj,dimobj,ns
     + ,m(adtyp),m(adsom),m(advoi),m(adflg)
     + ,m(adorig),m(adnume),m(adrefe)
     + ,m(adreff),m(adrefs),m(adnum) )
      close(nfic)
      call aldydl(m,nop5)
c     creation des voisinages
      nhcod=nbeobj
      hcod=0
      arets=0
      call aldyalc(m,nhcod,hcod,'lire nopo hcod')       ! hcode 
        if(hcod.le.0)goto 20000
      call aldyalc(m,ns*nbeobj,arets,'lire nopo arets')
        if(arets.le.0)goto 20000
      call qnu_vois(ns,nbeobj,m(adtyp),m(adsom)
     +           ,m(advoi),m(adrefe),nhcod,m(hcod),m(arets)
     +           ,xm(adcoor),nbsobj,dimobj)
      print*,'Fin de la lecture'
      call aldydl(m,hcod)
      call aldydl(m,arets)

      call aldydl(m,adorig)
      call aldydl(m,adnume)
      call aldydl(m,adflg)
      call aldydl(m,adnum)
      return

1000  continue
      print*,'ERREUR: LECTURE NOPO'
      close(nfic)
      status=1
      return

20000 continue ! erreurs d'allocation 
      print*,'LIRE NOPO A DETECTE UNE ERREUR D''ALLOCATION'
      print*,'ON DESALOUE'
      status=1
      if(adtyp.gt.0)call aldydl(m,adtyp)  ! types des elements (triangles)
      if(adsom.gt.0)call aldydl(m,adsom)  ! sommets des elements 
      if(advoi.gt.0)call aldydl(m,advoi)  ! voisins 
      if(adflg.gt.0)call aldydl(m,adflg)  ! flag de visibilite des aretes et faces
      if(adorig.gt.0)call aldydl(m,adorig) ! elements originaux
      if(adnume.gt.0)call aldydl(m,adnume) ! numeros original des elements
      if(adrefe.gt.0)call aldydl(m,adrefe) ! ref des elements ( numero de sous dom) 
      if(adreff.gt.0)call aldydl(m,adreff) ! ref aretes et faces 
      if(adcoor.gt.0)call aldydl(m,adcoor) ! coor des points 
      if(adrefs.gt.0)call aldydl(m,adrefs) ! refs points 
      if(adnum.gt.0)call aldydl(m,adnum)  ! numeros originaux points
      if(nop5.gt.0)call aldydl(m,nop5)
      if(hcod.gt.0)call aldydl(m,hcod)
      if(arets.gt.0)call aldydl(m,arets)
      call aldyimc(m)    ! etat du super tableau 
      close(nfic)
      end
c----------------------------------------------------------------
      subroutine mk_nopo1(nop5,lnop5,nop2,nbs,nbe,dim,ns
     + ,typ,som,voi,flg,orig,nume,refe,reff
     + ,refs,num)
      integer lnop5,nbs,nbe,dim,ns,nop2(27)
      integer nop5(lnop5)
      integer typ(nbe),som(dim+1,nbe),voi(dim+1,nbe),flg(nbe)
     +      ,orig(nbe),nume(nbe),refe(nbe)
     +      ,reff(2,nbe),refs(nbs),num(nbs)
      include 'decomp_gros_param.ins'
c========================================================================================
      integer nref(14),i5,i,j,k,err,nue,refff(10)
      integer mdftyp,mdfsom(8),mdfnbs,ndsde
      integer amf2ms(6)  ! correspondance aretes mdf --> arete B.D. dans tetraedre 
      integer fmf2ms(4)  ! correspondance faces  mdf --> arete B.D. dans tetraedre 
      data amf2ms/1,4,2,3,5,6/
      data fmf2ms/4,2,3,1/

      i5=1
      do i=1,nbs
        num(i)=i  !numeros des points 
      enddo
      i=0
      do nue=1,nop2(5)
        i=i+1
        flg(i)=-1
        orig(i)=0
        nume(i)=nue
        do k=1,2
          reff(k,i)=0
        enddo
        do k=1,10
          refff(k)=0
        enddo
        call addnp55(nop5,lnop5,i5,nop2(4),ndsde,mdfnbs,mdftyp,mdfsom
     +    ,nref,err)
c        print*,i,' typ=',mdftyp,' som=',(mdfsom(k),k=1,mdftyp),
c     +           ' refe=',mdfrfe,' nref=',(nref(k),k=1,mdftyp)
        if(err.ne.0) return                              
        if(mdftyp.eq.2)then     ! segment 
          typ(i)=segment
          refe(i)=ndsde               ! ref du segment 
          do k=1,2
            som(k,i)=mdfsom(k)
            refs(mdfsom(k))=nref(k)   ! ref des sommets 
          enddo
          j=0
          do k=3,4                    ! ref des aretes 
            j=j+1
            refff(j)=nref(k)
          enddo
          som(3,i)=som(1,i)
          call cd_reff(reff(1,i),refff)
        elseif(mdftyp.eq.3)then ! triangle 
          typ(i)=triangle
          refe(i)=ndsde                ! ref du triangle 
          do k=1,3
            som(k,i)=mdfsom(k)
            refs(mdfsom(k))=nref(k)    ! ref des sommets 
          enddo
          j=0
          do k=4,6                     ! ref des aretes 
            j=j+1
            refff(j)=nref(k)
          enddo
          call cd_reff(reff(1,i),refff)
        elseif(mdftyp.eq.4)then ! quadrangle 
          typ(i)=triangle
          refe(i)=ndsde                ! ref du quadrangle 
          do k=1,3
            som(k,i)=mdfsom(k)
            refs(mdfsom(k))=nref(k)    ! ref des sommets 
          enddo
          j=0
          do k=5,6                     ! ref des aretes 
            j=j+1
            refff(j)=nref(k)
          enddo
          refff(3)=0
          call cd_reff(reff(1,i),refff)
          call setbit1(1,flg(i),oui)
          call setbit1(2,flg(i),oui)
          call setbit1(3,flg(i),non)

          i=i+1
          orig(i)=0
          nume(i)=nue
          refe(i)=ndsde                  ! ref du quadrangle 
          typ(i)=triangle
          som(1,i)=mdfsom(1)
          som(2,i)=mdfsom(3)
          som(3,i)=mdfsom(4)
          refs(som(1,i))=nref(1)          ! ref des sommets 
          refs(som(2,i))=nref(3) 
          refs(som(3,i))=nref(4)  
          refff(1)     =0          ! ref des aretes 
          refff(2)     =nref(7)
          refff(3)     =nref(8)
          call cd_reff(reff(1,i),refff)
          call setbit1(1,flg(i),non)
          call setbit1(2,flg(i),oui)
          call setbit1(3,flg(i),oui)
        elseif(mdftyp.eq.5)then ! tetraedre 
          typ(i)=tetraedre
          refe(i)=ndsde                  ! ref du tetraedre 
          do k=1,4
            som(k,i)=mdfsom(k)
            refs(mdfsom(k))=nref(k)      ! ref des sommets 
          enddo
          do k=1,6                        ! ref des aretes 
            refff(amf2ms(k))=nref(k+4)
          enddo
          do k=1,4                     ! ref des faces 
            refff(6+fmf2ms(k))=nref(k+10)
          enddo  
          call cd_reff(reff(1,i),refff)
c          print*,'i=',i,'   som=',(som(k,i),k=1,4)
c          k=0
c          do j=7,10
c            if(refff(j).ne.0)k=k+1
c          enddo
c          if(k.ne.0)print*,'mk_nopo1: ',i,'   reff=',(refff(k),k=1,10)
c          print*,'     nref=',nref
        else 
          print*,'typ inconnu:',mdftyp
        endif
      enddo
      end
c--------------------------------------------------------------------
      subroutine lire_fmt(namfil,nbs,nbe,dim,coor,som,vois,typ,
     +         refs,refe,reff,status)
      integer nbs,nbe,coor,som,vois,typ,refs,refe,reff,dim,status
      character*(*) namfil
      include 'decomp_gros_param.ins'
      
      integer etiq,i,j,k,lname
      character*72 name
      logical exst
      integer ns,nf,na
      parameter(ns=3,nf=0,na=3)
c      ns=3   ! nombre de sommets par element
c      nf=0   ! nombre de faces par element
c      na=3   ! nombre d'aretes par element
      integer nhcod,arets,hcod

      name=namfil
      lname=len(namfil)
      name=name(1:lname)//'.am_fmt'
      lname=lname+7
      print*,'LECTURE FMT fichier "',name(1:lname),'"'
      status=0
      inquire(file=name(1:lname),exist=exst)
      if(.not. exst)then
        print*,'LIRE FMT: Fichier inexistant:',name(1:lname)
        status=1
        return
      endif
      etiq=11
      open(etiq,file=name(1:lname),form='FORMATTED')
      read(etiq,*)nbs,nbe
      if(nbs.gt.mxpts)then
        print*,' Trop de points:',nbs,'>',mxpts
        stop 'Trop de points'
      endif
      print*,' nombre de points=',nbs
      print*,' nombre d''elements=',nbe
      dim=2
      call aldyal(m,nbs,refs)      
          if(refs.le.0)goto 20000
      call aldyalc(m,nbe,refe,'lire fmt refe')      
          if(refe.le.0)goto 20000
      call aldyalc(m,dim*nbs,coor,'lire fmt coor')      ! coor
          if(coor.le.0)goto 20000
      call aldyalc(m,(dim+1)*nbe,som,'lire fmt som')       ! topo
          if(som.le.0)goto 20000
      call aldyalc(m,(dim+1)*nbe,vois,'lire fmt vois')      ! voisins
          if(vois.le.0)goto 20000
      call aldyalc(m,2*nbe,reff,'lire fmt reff') ! ref aretes et faces 
          if(reff.le.0)goto 20000   ! ref aretes et faces 
      call lec_fmt(etiq,nbs,nbe,dim,xm(coor),m(som),m(vois)
     +       ,m(refs),m(refe),status)
      if(status.ne.0)goto 20000
      nhcod=nbe
      call aldyalc(m,nhcod,hcod,'lire fmt hcod')       ! hcode 
          if(hcod.le.0)goto 20000
      call aldyalc(m,ns*nbe,arets,'lire fmt arets')
          if(arets.le.0)goto 20000
      call aldyalc(m,nbe,typ,'lire fmt typ')
          if(typ.le.0)goto 20000
      k=0
      do i=1,nbe
        m(typ+i-1)=triangle
        do j=1,2
          k=k+1
          m(reff+k-1)=0
        enddo
      enddo
      call qnu_vois(ns,nbe,m(typ),m(som),m(vois),m(refe),nhcod
     +                ,m(hcod),m(arets)
     +                ,xm(coor),nbs,dim)
      call aldydl(m,hcod)
      call aldydl(m,arets)
      return

20000 continue ! erreurs d'allocation 
      if(som.gt.0)call aldydl(m,som)
      if(vois.gt.0)call aldydl(m,vois)
      if(refe.gt.0)call aldydl(m,refe)
      if(refs.gt.0)call aldydl(m,refs)
      if(reff.gt.0)call aldydl(m,reff)
      if(coor.gt.0)call aldydl(m,coor)
      if(hcod.gt.0)call aldydl(m,hcod)
      if(arets.gt.0)call aldydl(m,arets)
      nbs=0
      nbe=0
      status=1
      end
c-----------------------------------------------------------------
      subroutine lec_fmt(etiq,nbs,nbe,dim,coor,som,vois
     +     ,refs,refe,status)
      integer etiq,nbs,nbe,status,dim
      real coor(dim,nbs)
      integer som(dim+1,nbe),vois(dim+1,nbe),refs(nbs),refe(nbe)
       
      integer i,k

      status=0
      read(etiq,*,end=888,err=888)((som(k,i),k=1,dim+1),i=1,nbe)
      read(etiq,*,end=888,err=888)((coor(k,i),k=1,dim),i=1,nbs)
      print*,' on lit les refs des triangles'
      read(etiq,*,end=887,err=888)(refe(i),i=1,nbe)
      print*,' on lit les refs des sommet'
      read(etiq,*,end=887,err=888)(refs(i),i=1,nbs)
887   continue
      close(etiq)
      return
888   continue
      status=1
      close(etiq)
      end
c--------------------------------------------------------------------
      subroutine lire_amdba3(namfil,nbs,nbe,dim,coor,som,vois,typ,
     +         refs,refe,reff,status)
      integer nbs,nbe,coor,som,vois,typ,refs,refe,reff,dim,status
      character*(*) namfil
      include 'decomp_gros_param.ins'
      
      integer etiq,i,j,k,lname,nbf,adrf,adfac
      character*72 name
      logical exst
      integer ns,nf,na
      parameter(ns=4,nf=4,na=6)
c      ns=4   ! nombre de sommets par element
c      nf=4   ! nombre de faces par element
c      na=6   ! nombre d'aretes par element
      integer nhcod,arets,hcod

      name=namfil
      lname=len(namfil)
      name=name(1:lname)//'.amdba3'
      lname=lname+7
      print*,'LECTURE AMDBA3 fichier "',name(1:lname),'"'
      status=0
      inquire(file=name(1:lname),exist=exst)
      if(.not. exst)then
        print*,'LIRE AMDBA3: Fichier inexistant:',name(1:lname)
        status=1
        return
      endif
      etiq=11
      open(etiq,file=name(1:lname),form='FORMATTED')
      read(etiq,*)nbs,nbe,nbf
      nbs=min(max(4,nbs),mxpts)
      print*,' nombre de points=',nbs
      print*,' nombre d''elements=',nbe
      print*,' nombre de faces=',nbf
      dim=3
      call aldyal(m,nbs,refs)      
          if(refs.le.0)goto 20000
      call aldyalc(m,nbe,refe,'lire amdba3 refe')      
          if(refe.le.0)goto 20000
      call aldyalc(m,dim*nbs,coor,'lire amdba3 coor')      ! coor
          if(coor.le.0)goto 20000
      call aldyalc(m,(dim+1)*nbe,som,'lire amdba3 som')       ! topo
          if(som.le.0)goto 20000
      call aldyalc(m,(dim+1)*nbe,vois,'lire amdba3 vois')      ! voisins
          if(vois.le.0)goto 20000
      call aldyalc(m,2*nbe,reff,'lire amdba3 reff') ! ref aretes et faces 
          if(reff.le.0)goto 20000   ! ref aretes et faces 
      call aldyalc(m,nbf,adrf,'lire_amdba3  adrf ref faces')      ! tableau de travail 1 
          if(adrf.le.0)goto 20000   ! ref faces
      call aldyalc(m,3*nbf,adfac,'lire_amdba3 adfac  faces')      ! tableau de travail 1 
          if(adfac.le.0)goto 20000   ! adr faces

      call lec_amdba3(etiq,nbs,nbe,dim,xm(coor),m(som),m(vois)
     +       ,m(refs),m(refe),status,nbf,m(adfac),m(adrf),m(reff))
      if(adrf.gt.0)call aldydl(m,adrf)
      if(adfac.gt.0)call aldydl(m,adfac)
      if(status.ne.0)goto 20000
      call aldyalc(m,nbe,typ,'lire amdba3 typ')
          if(typ.le.0)goto 20000
      do i=1,nbe
        m(typ+i-1)=tetraedre
      enddo
      nhcod=nbe
      call aldyalc(m,nhcod,hcod,'lire amdba3 hcod')       ! hcode 
          if(hcod.le.0)goto 20000
      call aldyalc(m,ns*nbe,arets,'lire amdba3 arets')
          if(arets.le.0)goto 20000
      call qnu_vois(ns,nbe,m(typ),m(som),m(vois),m(refe),nhcod
     +                ,m(hcod),m(arets)
     +                ,xm(coor),nbs,dim)
      call aldydl(m,hcod)
      call aldydl(m,arets)
      return

20000 continue ! erreurs d'allocation 
      print*,'LIRE_AMDBA3  ERREUR ALLOCATION'
      call aldyimc(m)
      if(som.gt.0)call aldydl(m,som)
      if(vois.gt.0)call aldydl(m,vois)
      if(refe.gt.0)call aldydl(m,refe)
      if(refs.gt.0)call aldydl(m,refs)
      if(reff.gt.0)call aldydl(m,reff)
      if(coor.gt.0)call aldydl(m,coor)
      if(typ.gt.0)call aldydl(m,typ)
      if(hcod.gt.0)call aldydl(m,hcod)
      if(arets.gt.0)call aldydl(m,arets)
      if(adrf.gt.0)call aldydl(m,adrf)
      if(adfac.gt.0)call aldydl(m,adfac)
      nbs=0
      nbe=0
      status=1
      end
c-----------------------------------------------------------------
      subroutine lec_amdba3(etiq,nbs,nbe,dim,coor,som,vois
     +     ,refs,refe,status,nbf_front,faces,refa,reff)
      integer etiq,nbs,nbe,status,dim,nbf_front
      real coor(dim,nbs)
      integer som(dim+1,nbe),vois(dim+1,nbe),refs(nbs),refe(nbe)
      integer faces(3,nbf_front),refa(nbf_front),reff(2,nbe)

      integer hcodf
      external hcodf
      include 'decomp_gros_param.ins'
       
      integer jj,nhcod,hcod,arets,refff(10)
      integer i,j,k,l,nue,nuf,h,p(3),s,mi,ma
      integer xnue,xnuf,xp(3),xs,xh,xmi,xma,nbf,nbp,xpt
      integer nusf(3,4)
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/

      status=0
      read(etiq,*,end=811,err=801)
     +    ((coor(k,i),k=1,dim),i=1,nbs)
      read(etiq,*,end=812,err=802)
     +    ((som(k,i),k=1,dim+1),i=1,nbe)                      
      read(etiq,*,end=813,err=803) (refa(j),j=1,nbf_front)               ! ref des faces frontieres
      read(etiq,*,end=814,err=804)((faces(k,j),k=1,3),j=1,nbf_front)     ! faces frontieres
      close(etiq)
      do i=1,nbs
        refs(i)=0
      enddo
c     recherche des faces frontiere dans les tetraedres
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
          p(l)=faces(l,nuf) 
          s=s+p(l)    ! somme des sommets 
        enddo
        h=hcodf(p,nbp,nhcod)   ! hcod de la face
        mi=p(1)
        ma=p(1)
        do l=2,nbp
          mi=min(mi,p(l))   ! min des sommets 
          ma=max(ma,p(l))   ! max des sommets 
        enddo
c       on parcourt le chainage hcod(h) pour rechercher un element ayant une face
c       identique a  p(1:3)
        xpt=m(hcod+h)
2       continue
        xnue=xpt/ns+1
c       print*,'nue=',nue,' nuf=',nuf,' xpt=',xpt,' xnue=',xnue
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
c             LA FACE NUF EST LA FACE XNUF DU TETRAEDRE XNUE
              call dc_reff(reff(1,xnue),refff)   ! decode reff
              refff(6+xnuf)=refa(nuf) ! affecte la ref de la face
              call cd_reff(reff(1,xnue),refff)   ! code reff
            else
              xpt=m(arets+xpt-1)  ! element suivant dans le chainage 
              goto 2
            endif
          else
            xpt=m(arets+xpt-1)  ! element suivant dans le chainage 
            goto 2
          endif
        else  ! on n'a pas trouve d'element contenant cette face????
          print*,'on n''a pas trouve d''element contenant la face',nuf
     +          ,' de sommets',(faces(l,nuf),l=1,3)
        endif
      enddo
      if(hcod.gt.0)call aldydl(m,hcod)
      if(arets.gt.0)call aldydl(m,arets)
      return

801   continue
      print*,'LEC_AMDBA3 ERREUR lecture coor'
      goto 850
802   continue
      print*,'LEC_AMDBA3 ERREUR lecture elms'
      goto 850
803   continue
      print*,'LEC_AMDBA3 ERREUR lecture ref faces'
      goto 850
804   continue
      print*,'LEC_AMDBA3 ERREUR lecture faces'
      goto 850
              
811   continue
      print*,'LEC_AMDBA3 END OFF FILE lecture coor'
      goto 850
812   continue
      print*,'LEC_AMDBA3 END OFF FILE lecture elms'
      goto 850
813   continue
      print*,'LEC_AMDBA3 END OFF FILE lecture ref faces'
      goto 850
814   continue
      print*,'LEC_AMDBA3 END OFF FILE lecture faces'
      goto 850
              
888   continue
      print*,'LEC_AMDBA3  ERREUR ALLOCATION'
      goto 850
 
850   continue
      call aldyimc(m)
      status=1
      if(hcod.gt.0)call aldydl(m,hcod)
      if(arets.gt.0)call aldydl(m,arets)
      close(etiq)
      end
c--------------------------------------------------------------------
      subroutine lire_amdba(namfil,nbs,nbe,dim,coor,som,vois,typ,
     +         refs,refe,reff,status)
      integer nbs,nbe,coor,som,vois,typ,refs,refe,reff,dim,status
      character*(*) namfil
      include 'decomp_gros_param.ins'
      
      integer etiq,i,j,k,lname
      character*72 name
      logical exst
      integer ns,nf,na
      parameter(ns=3,nf=0,na=3)
c      ns=3   ! nombre de sommets par element
c      nf=0   ! nombre de faces par element
c      na=3   ! nombre d'aretes par element
      integer nhcod,arets,hcod

      name=namfil
      lname=len(namfil)
      name=name(1:lname)//'.amdba'
      lname=lname+6
      print*,'LECTURE AMDBA fichier "',name(1:lname),'"'
      status=0
      inquire(file=name(1:lname),exist=exst)
      if(.not. exst)then
        print*,'LIRE AMDBA: Fichier inexistant:',name(1:lname)
        status=1
        return
      endif
      etiq=11
      open(etiq,file=name(1:lname),form='FORMATTED')
      read(etiq,*)nbs,nbe
      nbs=min(max(3,nbs),mxpts)
      print*,' nombre de points=',nbs
      print*,' nombre d''elements=',nbe
      dim=2
      call aldyal(m,nbs,refs)      
          if(refs.le.0)goto 20000
      call aldyalc(m,nbe,refe,'lire amdba refe')      
          if(refe.le.0)goto 20000
      call aldyalc(m,dim*nbs,coor,'lire amdba coor')      ! coor
          if(coor.le.0)goto 20000
      call aldyalc(m,(dim+1)*nbe,som,'lire amdba som')       ! topo
          if(som.le.0)goto 20000
      call aldyalc(m,(dim+1)*nbe,vois,'lire amdba vois')      ! voisins
          if(vois.le.0)goto 20000
      call aldyalc(m,2*nbe,reff,'lire amdba reff') ! ref aretes et faces 
          if(reff.le.0)goto 20000   ! ref aretes et faces 
      call lec_amdba(etiq,nbs,nbe,dim,xm(coor),m(som),m(vois)
     +       ,m(refs),m(refe),status)
      if(status.ne.0)goto 20000
      nhcod=nbe
      call aldyalc(m,nhcod,hcod,'lire amdba hcod')       ! hcode 
          if(hcod.le.0)goto 20000
      call aldyalc(m,ns*nbe,arets,'lire amdba arets')
          if(arets.le.0)goto 20000
      call aldyalc(m,nbe,typ,'lire amdba typ')
          if(typ.le.0)goto 20000
      k=0
      do i=1,nbe
        m(typ+i-1)=triangle
        do j=1,2
          k=k+1
          m(reff+k-1)=0
        enddo
      enddo
      call qnu_vois(ns,nbe,m(typ),m(som),m(vois),m(refe),nhcod
     +                ,m(hcod),m(arets)
     +                ,xm(coor),nbs,dim)
      call aldydl(m,hcod)
      call aldydl(m,arets)
      return

20000 continue ! erreurs d'allocation 
      if(som.gt.0)call aldydl(m,som)
      if(vois.gt.0)call aldydl(m,vois)
      if(refe.gt.0)call aldydl(m,refe)
      if(refs.gt.0)call aldydl(m,refs)
      if(reff.gt.0)call aldydl(m,reff)
      if(coor.gt.0)call aldydl(m,coor)
      if(hcod.gt.0)call aldydl(m,hcod)
      if(arets.gt.0)call aldydl(m,arets)
      nbs=0
      nbe=0
      status=1
      end
c-----------------------------------------------------------------
      subroutine lec_amdba(etiq,nbs,nbe,dim,coor,som,vois
     +     ,refs,refe,status)
      integer etiq,nbs,nbe,status,dim
      real coor(dim,nbs)
      integer som(dim+1,nbe),vois(dim+1,nbe),refs(nbs),refe(nbe)
       
      integer i,k,jj

      status=0
      read(etiq,*,end=888,err=888)
     +    (jj,(coor(k,i),k=1,dim),refs(i),i=1,nbs)
      read(etiq,*,end=888,err=888)
     +    (jj,(som(k,i),k=1,dim+1),refe(i),i=1,nbe)
      close(etiq)
      return
888   continue
      status=1
      close(etiq)
      end
c--------------------------------------------------------------------
      subroutine lire_msh33(namfil,nbs,nbe,dim,coor,som,vois,typ,
     +         refs,refe,reff,status)
      integer nbs,nbe,coor,som,vois,typ,refs,refe,reff,dim,status
      character*(*) namfil
      include 'decomp_gros_param.ins'
      
      integer etiqs,etiqe,i,j,k,lname,nbs_init
      character*72 name
      logical exst
      integer ns,nf,na
      parameter(ns=4,nf=4,na=6)
c      ns=4   ! nombre de sommets par element
c      nf=4   ! nombre de faces par element
c      na=6   ! nombre d'aretes par element
      integer nhcod,arets,hcod
      logical noboite
       
      coor=0
      som=0
      vois=0
      typ=0
      vois=0
      refs=0
      refe=0
      reff=0
      hcod=0
      arets=0
      dim=3
      name=namfil
      lname=len(namfil)
      print*,'LECTURE MSH3 fichier "',name(1:lname),'"'
      status=0
      inquire(file=name(1:lname)//'.points',exist=exst)
      etiqs=11
      if(.not. exst)then
        print*,'LIRE MSH3: Fichier inexistant:',name(1:lname)//'.points'
        etiqs=0
      else
        open(etiqs,file=name(1:lname)//'.points',form='FORMATTED')
      endif
      noboite=.true.
      inquire(file=name(1:lname)//'.noboite',exist=exst)
      if(.not. exst)then
        print*,'LIRE MSH3: Fichier inexistant:'
     +          ,name(1:lname)//'.noboite'
        noboite=.false.
        inquire(file=name(1:lname)//'.noboiteb',exist=exst)
        if(.not. exst)then
          print*,'LIRE MSH3: Fichier inexistant:'
     +          ,name(1:lname)//'.noboiteb'
          status=1
          return
        endif
      endif
      etiqe=12
      if(noboite)then
        open(etiqe,file=name(1:lname)//'.noboite'
     +            ,form='FORMATTED')
      else
        open(etiqe,file=name(1:lname)//'.noboiteb'
     +            ,form='UNFORMATTED')
      endif
123   continue
      if(noboite)then
        read(etiqe,*,err=999)nbe,nbs,nbs_init  
      else
        read(etiqe,err=999)nbe,nbs,nbs_init  
      endif
      print*,' Nombre d''elements:',nbe
      print*,' Nombre d''elements:',nbs
      print*,' Nombre de sommets initiaux:',nbs_init  

      call aldyalc(m,nbs,refs,'lire msh3 refs')      
          if(refs.le.0)goto 20000
      call aldyalc(m,dim*nbs,coor,'lire msh3 coor')      ! coor
          if(coor.le.0)goto 20000
      call aldyalc(m,nbe,refe,'lire msh3 refe')      
          if(refe.le.0)goto 20000
      call aldyalc(m,(dim+1)*nbe,som,'lire msh3 som')       ! topo
          if(som.le.0)goto 20000
      call aldyalc(m,(dim+1)*nbe,vois,'lire msh3 vois')      ! voisins
          if(vois.le.0)goto 20000
      call aldyalc(m,2*nbe,reff,'lire msh3 reff') ! ref aretes et faces 
          if(reff.le.0)goto 20000   ! ref aretes et faces 
      call aldyalc(m,nbe,typ,'lire msh3 typ')
          if(typ.le.0)goto 20000
      k=0
      do i=1,nbe
        do j=1,2
          k=k+1
          m(reff+k-1)=0
        enddo
      enddo
      call lec_msh33(etiqs,etiqe,nbs,nbe,dim,xm(coor),m(som)
     +   ,m(vois),m(typ),m(refs),m(refe),m(reff),status,noboite)
      if(status.ne.0)goto 20000
      nhcod=nbe
      call aldyalc(m,nhcod,hcod,'lire msh3 hcod')       ! hcode 
          if(hcod.le.0)goto 20000
      call aldyalc(m,ns*nbe,arets,'lire msh3 arets')
          if(arets.le.0)goto 20000
      call qnu_vois(ns,nbe,m(typ),m(som),m(vois),m(refe),nhcod
     +                ,m(hcod),m(arets)
     +                ,xm(coor),nbs,dim)
      call aldydl(m,hcod)
      call aldydl(m,arets)
      return

999   continue
      noboite=.false.
      open(etiqe,file=name(1:lname)//'.noboiteb'
     +            ,status='OLD',form='UNFORMATTED')
      goto 123

20000 continue ! erreurs d'allocation 
      if(som.gt.0)call aldydl(m,som)
      if(typ.gt.0)call aldydl(m,typ)
      if(vois.gt.0)call aldydl(m,vois)
      if(refe.gt.0)call aldydl(m,refe)
      if(refs.gt.0)call aldydl(m,refs)
      if(reff.gt.0)call aldydl(m,reff)
      if(coor.gt.0)call aldydl(m,coor)
      if(hcod.gt.0)call aldydl(m,hcod)
      if(arets.gt.0)call aldydl(m,arets)
      nbs=0
      nbe=0
      status=1
      end
c-----------------------------------------------------------------
      subroutine lec_msh33(etiqs,etiqe,nbs,nbe,dim,coor,som,vois
     +     ,typ,refs,refe,reff,status,noboite)
      integer etiqs,etiqe,nbs,nbe,status,dim
      real coor(dim,nbs)
      integer som(dim+1,nbe),vois(dim+1,nbe),refs(nbs),refe(nbe)
      integer reff(2,nbe),typ(nbe)
      logical noboite
       
      include 'decomp_gros_param.ins'
      integer i,j,k,nbs_init,refff(10)
      real bidon

      status=0
      do i=1,nbe
        typ(i)=tetraedre
      enddo
      do i=1,nbs
        refs(i)=0
      enddo
      print*,' Lecture des',nbe,' tetraedres et des refs'
      if(noboite)then
        read(etiqe,*,end=888,err=888)((som(k,i),k=1,dim+1),i=1,nbe)
      else
        read(etiqe,end=888,err=888)((som(k,i),k=1,dim+1),i=1,nbe)
      endif
      print*,' Lecture des',nbs,' coordonnees'
      if(noboite)then
        do i=1,nbs
          read(etiqe,*,err=888,end=888)(coor(k,i),k=1,dim)
        enddo
      else
          read(etiqe,err=888,end=888)((coor(k,i),k=1,dim),i=1,nbs)
      endif
      if(etiqs.gt.0)then ! si fichier des points existe
        read(etiqs,*,end=888,err=888)nbs_init
        print*,' on lit les coors et les refs des',nbs_init
     +   ,' sommets de peau'
        do i=1,nbs_init
          read(etiqs,*,end=888,err=888)(coor(k,i),k=1,dim),refs(i)
        enddo
        close(etiqs)
      endif                
      if(noboite)then
        read(etiqe,*,err=1,end=1)bidon
      else
        read(etiqe,err=1,end=1)bidon
      endif
      print*,' Lecture des voisins'
      if(noboite)then
        read(etiqe,*,err=1,end=1)((vois(k,j),k=1,dim+1),j=1,nbe)
      else
        read(etiqe,err=1,end=1)((vois(k,j),k=1,dim+1),j=1,nbe)
      endif
      print*,' Lecture des numero de sous_domaine'
      if(noboite)then
        read(etiqe,*,err=1,end=1)(refe(j),j=1,nbe)   ! numero de sous-domaine 
      else
        read(etiqe,err=1,end=1)(refe(j),j=1,nbe)   ! numero de sous-domaine 
      endif
      print*,' Lecture des numeros de references des aretes'
     +      ,' et des faces des tetraedres'
      do i=1,nbe
        if(noboite)then
          read(etiqe,*,err=1,end=1)(refff(k),k=1,10)
        else
          read(etiqe,err=1,end=1)(refff(k),k=1,10)
        endif
        call cd_reff(reff(1,i),refff)
      enddo
1     continue
      close(etiqe)
      return

888   continue
      status=1
      close(etiqs)
      close(etiqe)
      end
c--------------------------------------------------------------------
      subroutine lire_msh22(namfil,nbs,nbe,dim,coor,som,vois,typ,
     +         refs,refe,reff,status)
      integer nbs,nbe,coor,som,vois,typ,refs,refe,reff,dim,status
      character*(*) namfil
      include 'decomp_gros_param.ins'
      
      integer etiqs,etiqe,i,j,k,lname
      character*72 name
      logical exst
      integer ns,nf,na
      parameter(ns=3,nf=0,na=3)
c      ns=3   ! nombre de sommets par element
c      nf=0   ! nombre de faces par element
c      na=3   ! nombre d'aretes par element
      integer nhcod,arets,hcod
      integer is,if,indx,nbss,ff(128)
       
      coor=0
      som=0
      vois=0
      typ=0
      vois=0
      refs=0
      refe=0
      reff=0
      hcod=0
      arets=0
      dim=3
      name=namfil
      lname=len(namfil)
      print*,'LECTURE MSH2 fichier "',name(1:lname),'"'
      status=0
      inquire(file=name(1:lname)//'.points',exist=exst)
      if(.not. exst)then
        print*,'LIRE MSH2: Fichier inexistant:',name(1:lname)//'.points'
        status=1
        return
      endif
      etiqs=11
      open(etiqs,file=name(1:lname)//'.points',form='FORMATTED')
      read(etiqs,*)nbs
      print*,' nombre de points=',nbs
      nbs=min(max(3,nbs),mxpts)
      inquire(file=name(1:lname)//'.faces',exist=exst)
      if(.not. exst)then
        print*,'LIRE MSH2: Fichier inexistant:',name(1:lname)//'.faces'
        status=1
        return
      endif
      etiqe=12
      open(etiqe,file=name(1:lname)//'.faces',form='FORMATTED')
      read(etiqe,*)nbe
      print*,' nombre d''elements=',nbe
c     premiere lecture des faces pour evaluer combien on cree de points et de faces
      if=0    ! nombre de faces crees en plus 
      is=0    ! nombre de sommets crees en plus
      do indx=1,nbe
        read(etiqe,*)nbss,(ff(k),k=1,nbss)
        if(nbss.le.1)then 
          print*,'ERREUR  FACE',indx,' NOMBRE DE SOMMETS=',NBSS,ff(1)
          return
        elseif(nbss.eq.4)then ! on cree 2 faces triangulaires
          if=if+1
        elseif(nbss.gt.4)then  ! on etoile a partir du barycentre 
         is=is+1
         if=if+nbss-1
        endif
      enddo
      rewind(etiqe)
      read(etiqe,*)nbe        ! nombre de FACES 
      print*,'On cree ',is,' sommets de plus'
      print*,'On cree ',if,' faces de plus'
      nbs=nbs+is
      nbe=nbe+if

      call aldyalc(m,nbs,refs,'lire msh2 refs')      
          if(refs.le.0)goto 20000
      call aldyalc(m,dim*nbs,coor,'lire msh2 coor')      ! coor
          if(coor.le.0)goto 20000
      call aldyalc(m,nbe,refe,'lire msh2 refe')      
          if(refe.le.0)goto 20000
      call aldyalc(m,(dim+1)*nbe,som,'lire msh2 som')       ! topo
          if(som.le.0)goto 20000
      call aldyalc(m,(dim+1)*nbe,vois,'lire msh2 vois')      ! voisins
          if(vois.le.0)goto 20000
      call aldyalc(m,2*nbe,reff,'lire msh2 reff') ! ref aretes et faces 
          if(reff.le.0)goto 20000   ! ref aretes et faces 
      call aldyalc(m,nbe,typ,'lire msh2 typ')
          if(typ.le.0)goto 20000
      k=0
      do i=1,nbe
        do j=1,2
          k=k+1
          m(reff+k-1)=0
        enddo
      enddo
      call lec_msh22(etiqs,etiqe,is,if,nbs,nbe,dim,xm(coor),m(som)
     +   ,m(vois),m(typ),m(refs),m(refe),m(reff),status)
      if(status.ne.0)goto 20000
      nhcod=nbe
      call aldyalc(m,nhcod,hcod,'lire msh2 hcod')       ! hcode 
          if(hcod.le.0)goto 20000
      call aldyalc(m,ns*nbe,arets,'lire msh2 arets')
          if(arets.le.0)goto 20000
      call qnu_vois(ns,nbe,m(typ),m(som),m(vois),m(refe),nhcod
     +                ,m(hcod),m(arets)
     +                ,xm(coor),nbs,dim)
      call aldydl(m,hcod)
      call aldydl(m,arets)
      return

20000 continue ! erreurs d'allocation 
      if(som.gt.0)call aldydl(m,som)
      if(typ.gt.0)call aldydl(m,typ)
      if(vois.gt.0)call aldydl(m,vois)
      if(refe.gt.0)call aldydl(m,refe)
      if(refs.gt.0)call aldydl(m,refs)
      if(reff.gt.0)call aldydl(m,reff)
      if(coor.gt.0)call aldydl(m,coor)
      if(hcod.gt.0)call aldydl(m,hcod)
      if(arets.gt.0)call aldydl(m,arets)
      nbs=0
      nbe=0
      status=1
      end
c-----------------------------------------------------------------
      subroutine lec_msh22(etiqs,etiqe,is,if,nbs,nbe,dim,coor,som,vois
     +     ,typ,refs,refe,reff,status)
      integer etiqs,etiqe,nbs,nbe,status,dim
      real coor(dim,nbs)
      integer som(dim+1,nbe),vois(dim+1,nbe),refs(nbs),refe(nbe)
      integer if,is,reff(2,nbe),typ(nbe)
       
      include 'decomp_gros_param.ins'
      integer i,j,k,indx,nb,ff(128),refff(10)
      integer rff,ra(128)

      status=0
      print*,' on lit les sommets et les refs des sommet'
      read(etiqs,*,end=888,err=888)((coor(k,i),k=1,dim),refs(i),i=1,nbs)
      print*,' on lit les faces et les refs des triangles'
      i=0
      do indx=1,nbe-if
        do k=1,10
           refff(k)=0
        enddo
        read(etiqe,*,end=888,err=888)nb,(ff(k),k=1,abs(nb))
     +                           ,rff,(ra(k),k=1,abs(nb))
        if(nb.le.1)then
          print*,'ERREUR  FACE',indx,' NOMBRE DE SOMMETS=',NB,ff(1)
          goto 888
        elseif(nb.eq.2)then
          print*,'WARNING: la face',indx,' a 2 sommet?'
          i=i+1
          som(1,i)=ff(1)
          som(2,i)=ff(2) 
          som(3,i)=ff(1) 
          refe(i)=rff
          refff(1)=ra(1)
          refff(2)=ra(2)
          refff(3)=ra(1)
          typ(i)=segment
          call cd_reff(reff(1,i),refff)
        elseif(nb.eq.3)then
          i=i+1
          do  k=1,3
            som(k,i)=ff(k) 
            refff(k)=ra(k)
          enddo
          refe(i)=rff
          typ(i)=triangle
          call cd_reff(reff(1,i),refff)
        elseif(nb.eq.4)then  ! on cree 2 som triangulaires
          i=i+1
          do  k=1,3
            som(k,i)=ff(k) 
            refff(k)=ra(k)
          enddo
          refff(3)=0
          typ(i)=triangle
          refe(i)=rff
          call cd_reff(reff(1,i),refff)
          i=i+1
          som(1,i)=ff(1)
          som(2,i)=ff(3) 
          som(3,i)=ff(4)
          typ(i)=triangle
          refff(1)=0
          refff(2)=ra(3) 
          refff(3)=ra(4)
          refe(i)=rff
          call cd_reff(reff(1,i),refff)
        else  ! on etoile a partir du barycentre 
c        creer un point au milieu
         is=is-1
         do k=1,3
           coor(k,nbs-is)=0.
         enddo
         do j=1,nb
           do k=1,3
             coor(k,nbs-is)=coor(k,nbs-is)+coor(k,ff(j))
           enddo
         enddo
         do k=1,3
           coor(k,nbs-is)=coor(k,nbs-is)/nb
         enddo
c        relie ce point a touts les coord de la face
         do j=1,nb
           i=i+1
           refe(i)=rff
           typ(i)=triangle
           som(1,i)=nbs-is
           som(2,i)=ff(j)
           if(j+1.gt.nb)then
             som(3,i)=ff(1)
           else
             som(3,i)=ff(j+1)
           endif
           refff(1)=ra(j)
           refff(2)=0
           refff(3)=0
           call cd_reff(reff(1,i),refff)
         enddo
        endif
      enddo
      close(etiqs)
      close(etiqe)
      return

888   continue
      status=1
      close(etiqs)
      close(etiqe)
      end
c---------------------------------------------------------------
      subroutine qnu_vois(ns,nbe,typ,som,voi,refe,nhcod,hcod
     +     ,arets,coor,nbs,dim)
      integer ns,nbe,nbs,nhcod,dim
      integer typ(nbe),som(dim+1,nbe),voi(dim+1,nbe),hcod(0:nhcod-1)
      integer arets(0:ns*nbe-1),refe(nbe)
      real coor(dim,nbs)
c     calcul les voisins des elements
      integer hcodf
      external hcodf
      integer nbside,subtyp
      real volumeg,volume4
      external nbside,subtyp,volumeg,volume4
c=========================================================================================
      include 'decomp_gros_param.ins'
c      integer   quadrangle  ,tetraedre  ,triangle  ,segment    ! type des elements
c      parameter(quadrangle=4,tetraedre=5,triangle=3,segment=2)
      integer i,j,k,l,nue,nuf,h,p(3),s,mi,ma
      integer nusf(3,4),nust(2,3),nuss(2,3)
      integer xnue,xnuf,xp(3),xs,xh,xmi,xma,nbf,nbp,xpt
      real vol1,vol2
      integer inivoi
      parameter( inivoi=-2**30 )
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data nust/2,3 ,3,1 ,1,2/   ! norme simplex pour triangles
      data nuss/1,2 ,1,2 ,1,2/
       
      print*,'Calcul des voisins  et verifications nbs=',nbs
c     verification des sens
      do nue=1,nbe
        vol1=volumeg(som(1,nue),typ(nue),coor,dim,nbs)
        if(typ(nue).eq.tetraedre)then
          vol2=volume4(som(1,nue),coor,nbs)
        else
          vol2=vol1
        endif
        if(vol1.le.0. .or. vol2.le.0.)then
          print*,nue,' ERREUR simplex',(som(k,nue),k=1,dim+1)
     +        ,' vol1=',vol1,' vol2=',vol2
        endif
      enddo
      do i=0,nhcod-1
        hcod(i)=-ns
      enddo
      do nue=1,nbe   ! pour touts les elements 
        do l=1,ns
          voi(l,nue)=inivoi  ! voisins non initialises 
        enddo
        nbf=nbside(typ(nue))  ! nombre de cotes/faces 
        nbp=nbside(subtyp(typ(nue)))  ! nombre de sommets sur un cote/face 
        do nuf=1,nbf    ! pour les  cotes/faces 
          do l=1,nbp    ! pour les sommets sur ce cote/face 
            if(typ(nue).eq.triangle)then
              p(l)=som(nust(l,nuf),nue) 
            elseif(typ(nue).eq.tetraedre)then
              p(l)=som(nusf(l,nuf),nue) 
            elseif(typ(nue).eq.segment)then
              p(l)=som(nuss(l,nuf),nue) 
            else
              goto 100
            endif
          enddo
          h=hcodf(p,nbp,nhcod)
          k=nuf+ns*(nue-1)-1
          arets(k)=hcod(h)
          hcod(h)=k
        enddo
100     continue
      enddo
      
      print*,'calcul voisins: 2ieme passe'

      do nue=1,nbe   ! pour touts les elements 
        nbf=nbside(typ(nue))  ! nombre de cotes/faces 
        nbp=nbside(subtyp(typ(nue)))  ! nombre de sommets sur un cote/face 
        do nuf=1,nbf    ! pour les 3 cotes 
          if(voi(nuf,nue).eq.inivoi)then ! si voisin non initialise 
            s=0
            do l=1,nbp
              if(typ(nue).eq.triangle)then
                p(l)=som(nust(l,nuf),nue) 
              elseif(typ(nue).eq.tetraedre)then
                p(l)=som(nusf(l,nuf),nue) 
              elseif(typ(nue).eq.segment)then
                p(l)=som(nuss(l,nuf),nue) 
              else
                goto 200
              endif
              s=s+p(l)    ! somme des sommets 
            enddo
            h=hcodf(p,nbp,nhcod)
            mi=p(1)
            ma=p(1)
            do l=2,nbp
              mi=min(mi,p(l))   ! min des sommets 
              ma=max(ma,p(l))   ! max des sommets 
            enddo
c            on parcourt le chainage hcod(h) pour rechercher un element ayant une arete
c              identique a l'arete p(1:2)
            xpt=hcod(h)
2           continue
            xnue=xpt/ns+1
c            print*,'nue=',nue,' nuf=',nuf,' xpt=',xpt,' xnue=',xnue
            if(xnue.eq.nue)then      ! si on passe sur l'element en cours, on saute 
              xpt=arets(xpt)
              goto 2
            elseif(xpt.ge.0)then
              xnuf=mod(xpt,ns)+1     ! pour le cote/face xnuf  de l'element xnue
              xs=0
              do l=1,nbp
                if(typ(nue).eq.triangle)then
                  xp(l)=som(nust(l,xnuf),xnue) 
                elseif(typ(nue).eq.tetraedre)then
                  xp(l)=som(nusf(l,xnuf),xnue) 
                elseif(typ(nue).eq.segment)then
                  xp(l)=som(nuss(l,xnuf),xnue) 
                else
                  goto 200
                endif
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
cx                    print*,' p=',(p(k),k=1,nbp)
cx                    print*,'xp=',(xp(k),k=1,nbp)
cx                    print*,' mi=',mi,' ma=',ma,' h=',h
cx                    print*,' nue=',nue,' nuf=',nuf
cx     +                    ,' xnue=',xnue,' xnuf=',xnuf
                  if(refe(nue).eq.refe(xnue))then ! meme sous dom 
                    voi(nuf,nue)=xnue
                    voi(xnuf,xnue)=nue
                  else
                    voi(nuf,nue)=-xnue
                    voi(xnuf,xnue)=-nue
                  endif
                else
                  xpt=arets(xpt)  ! element suivant dans le chainage 
                  goto 2
                endif
              else
                xpt=arets(xpt)  ! element suivant dans le chainage 
                goto 2
              endif
            else
              voi(nuf,nue)=0   ! pas de voisin ---> arete de peau 
            endif
          endif
        enddo
200     continue
      enddo
      do nue=1,nbe   ! pour touts les elements 
c        print*,'nue=',nue
c     +        ,' sommets=',(som(l,nue),l=1,nbside(typ(nue)))
c     +        ,' voisins=',(voi(l,nue),l=1,nbside(typ(nue)))
c        
        nbf=nbside(typ(nue))  ! nombre de cotes/faces 
        nbp=nbside(subtyp(typ(nue)))  ! nombre de sommets sur un cote/face 
        do l=1,nbf
          j=abs(voi(l,nue))
          if(j.gt.nbe)then
            print*,' nbe=',nbe
            print*,' nue=',nue,' l=',l
            print*,'  vois=',j,' soms=',(som(k,j),k=1,nbf)
          endif
        enddo
      enddo
      end
c--------------------------------------------------------------------------------------
      subroutine addnp55 (m,lm,ia,ncopnp,ndsde,npo,ncge,nopoi,nref,err)
c ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c             s.p. addnp55
c ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c  but : clear le tableau nop5
c ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c  programmeur : f. hecht inria
c ......................................................................
      integer lm,m(lm),npo,nopoi(8),nref(14),err,ia,ncopnp
      integer ns(3:5),na(3:5),ng(3:5),nf(3:5)
      integer ncge,ndsde,nmae,ining,ka,ks,kf,k1,i
      data ns /3,4,4/
      data na /3,4,6/
      data ng /6,8,14/
      data nf /0,0,4/

      err = 0
      ncge=m(ia)
      if(ncge.ne.3.and.ncge.ne.4.and.ncge.ne.5) then
       print *,'addnop5: erreur type de l''element =',ncge
       err = -105
       return
      endif
      ia=ia+1
      nmae=m(ia)
      ia=ia+1
      ndsde=m(ia)
      ia=ia+1
      npo=m(ia)
      if(npo.gt.5.and.ncopnp.eq.1) goto 9995
      do i=1,npo
        ia=ia+1
        if(ncopnp.eq.1) nopoi(i)=m(ia)
      enddo
      if (ncopnp.ne.1) then
        ia=ia+1
        npo=m(ia)
        if(npo.gt.5) goto 9995
        do i=1,npo
          ia=ia+1
          nopoi(i)=m(ia)
        enddo
      endif
      do i=1,14
        nref(i)=0
      enddo
      ia=ia+1
      if (nmae.eq.0) return
      if (ncge.gt.7) return
      ining=m(ia)
      ks=ns(ncge)      ! sommets 
      ka=ks+na(ncge)   ! sommets + aretes 
      kf=ka+nf(ncge)   ! sommets + aretes + faces 
      goto (30,40,50) ining
30    continue
        k1=ka+1
        if(k1.gt.kf) goto 9999
        do i=k1,kf  ! faces
          ia=ia+1
          nref(i)=m(ia)
        enddo
40    continue
        k1=ks+1
        if(k1.gt.ka) goto 9999
        do i=k1,ka      ! aretes 
          ia=ia+1
          nref(i)=m(ia)
        enddo
50    continue
        k1=1
        if(k1.gt.ks) goto 9999
        do i=1,ks     ! sommets 
          ia=ia+1
          nref(i)=m(ia)
        enddo
        ia=ia+1
        return
 9999 write(*,9998 ) ining,ncge
 9998 format (' il y a une incompatibilite entre les numeros de '
     &,'references et le type de l element',/,/,' ining =',i9,/,
     &' ncge =',i9,/,/,'erreur dans addnp55',/,132('&'))
      err = 1
      return
 9995 write (*,*) ' nb point trop grand dans nop5 ',npo
      err=2
      end
c--------------------------------------------------------------------------------------
      subroutine setbit1(i,mot,bit)
      integer i,mot,bit
c     force le ieme bit de mot a la valeur bit
c================================================================
      integer mask(0:31)          ! masqs valant 2**i ( pour setbit) 
      integer nmask(0:31)         ! masqs valant not(mask) ( pour setbit) 
      integer j      

c     mask31
      do j=0,31
        mask(j)=2**i
        nmask(j)=not(mask(j))
      enddo
      if(bit.eq.0)then
        mot=iand(mot,nmask(i))
      else
        mot=ior(mot,mask(i))
      endif
      end
c--------------------------------------------------------------------------------------
      subroutine ecrire_fls(namfil,nbe,nbs,dim,coor,som,vois,typ,cluster
     +       ,nbelm,refe,refs,reff,nbcluster,nb
     +       ,wsolu,nu_inits,nu_inite,clu_vois,nbclu_vois)
      character*(*) namfil
      integer nbe,nbs,dim,nbcluster,nb
      integer som(dim+1,nbe),vois(dim+1,nbe),cluster(nbe),typ(nbe)
      integer nbelm(nbcluster),refe(nbe),refs(nbs),reff(2,nbe)
      real coor(dim,nbs)
      logical wsolu
      integer nu_inits(nbs),nu_inite(nbe)
      integer clu_vois(nbcluster,nbcluster),nbclu_vois(nbcluster)
      include 'decomp_gros_param.ins'
      integer longg
      external longg
      integer nbside,subtyp
      external nbside,subtyp
        
      character*255 nomfic
      integer i,ii,i1,j,k,k1,kk,s,ss(4),clu,old,nfic,long,nbb
      integer clusom,clurefe,clurefs,clureff,clucoor,clutyp,nuclu,flag
      integer cluinits,cluinite,refff(10)
      integer nbeclu,nbsclu
      integer nsglb,ntglb,nfcglb,nndmx,nntdmx,nnfdmx,lgmx
      integer nfac_fr
      integer nusf(3,4),ptinterf,nbinterf
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      
      nsglb=nbs
      ntglb=nbe
      nfcglb=0
      nndmx=0
      nntdmx=0
      nnfdmx=0
      lgmx=0
      
      nomfic=namfil
      long=len(namfil)
      do i=long,1,-1
        if(nomfic(i:i).eq.'/')then
          do j=i,1,-1
            nomfic(j:j)=' '
          enddo
        endif
      enddo
2     continue
      i=index(nomfic,'.nopo')
      if(i.ne.0)then
        do j=i,long
          nomfic(j:j)=' '
        enddo
      endif
      long=longg(nomfic)
      
c     calcul des clusters voisins des clusters
      do i=1,nbcluster
        do j=1,nbcluster
          clu_vois(j,i)=0
        enddo
      enddo
      do i=1,nbe    ! pour tout les tetraedres
        do k=1,nbside(typ(i)) ! pour chaque faces
          j=abs(vois(k,i))
          if(j.ne.0)then
            if(cluster(i).ne.cluster(j))then
              clu_vois(cluster(j),cluster(i))=cluster(j) ! cluster(j) voisin de cluster(i)
            endif
          else ! face frontiere
            nfcglb=nfcglb+1
          endif
        enddo
      enddo
      do i=1,nbcluster
        nbclu_vois(i)=nbcluster
        call compres0(clu_vois(1,i),nbclu_vois(i))
      enddo
      print*,' NB=',nb
      print*,' dim=',dim,' nbe=',nbe,' nbs=',nbs
      print*,' nbcluster=',nbcluster
     +            ,' [',nb,' ...',nb+nbcluster-1,']'
      do i=1,nbcluster
        print*,'      cluster',i+nb-1,' clusters voisins:'
     +         ,(clu_vois(k,i)+nb-1,k=1,nbclu_vois(i))
      enddo

c     regroupe les elements de meme cluster
      call aldyalc(m,nbe,old,'ecrire fls old')      ! tableau de travail 
      call aldyalc(m,nbe,clu,'ecrire fls clu')      ! tableau de travail 
      do i=1,nbe
          m(clu+i-1)=cluster(i)
          m(old+i-1)=i
      enddo
      call heapi2(m(clu),m(old),nbe)  ! tri / numero de cluster

c     ecriture des fls
      nuclu=0
      do nbb=nb,nb+nbcluster-1    ! pour tous les clusters
        nuclu=nuclu+1    ! numero du cluster
        nomfic(long+1:)='-'
        write(nomfic(long+2:),'(i5.5)')nbb
        nfic = 13
        call trunit(nfic)
        print *,'nom du fichier FLS des resultats: '
     $       ,nomfic(1:long+6)
        print*,'   nbcluster=',nbcluster,' nb=',nb
     +          ,' nbb=',nbb,' nuclu=',nuclu
        open(nfic,file=nomfic(1:long+6),form='FORMATTED' )
         
        write(nfic,*) nbb ! numero de cluster
        nbeclu=1
        do ii=1,nbe 
          if(m(old+ii-1).gt.0)then  ! le sous domain considere
            if(m(clu+ii-1).eq.nuclu)then  ! le cluster considere
              nbeclu=nbeclu+1
            endif
          endif
        enddo
        nbeclu=nbeclu-1
        print*,'   nbeclu=',nbeclu
        if(nbeclu.le.0)return
        call aldyalc(m,(dim+1)*nbeclu,clusom,'ecrire fls clusom')  ! alloue elements pour un cluster
        call aldyalc(m,nbeclu,clurefe,'ecrire fls clurefe')  ! alloue refe pour un cluster
        call aldyalc(m,nbeclu,cluinite,'ecrire fls cluinite')  ! alloue inite pour un cluster
        call aldyalc(m,nbeclu,clutyp,'ecrire fls clutyp')   ! alloue typ pour un cluster
        call aldyalc(m,2*nbeclu,clureff,'ecrire fls clureff')  ! alloue reff pour un cluster
        nbeclu=1
        do ii=1,nbe  ! mettre som(old) dans clusom
          if(m(old+ii-1).gt.0)then  ! le sous domain considere
            if(m(clu+ii-1).eq.nuclu)then  ! le cluster considere
              i=m(old+ii-1)
              do k=1,nbside(typ(i))
                m(clusom+(dim+1)*nbeclu-dim-1+k-1)=som(k,i) ! on met les elements
              enddo
              m(clurefe+nbeclu-1)=refe(i) ! on met les refe
              m(cluinite+nbeclu-1)=nu_inite(i) ! on met le numero initial de l'element
              m(clutyp+nbeclu-1)=typ(i) ! on met les types
              do j=1,2
                m(clureff+2*(nbeclu-1)+j-1)=reff(j,i) ! on met les reff
              enddo
cx              print*,nbeclu,' som=',(som(k,i),k=1,nbside(typ(i)))
              nbeclu=nbeclu+1
            endif
          endif
        enddo
        nbeclu=nbeclu-1
c       fabrique des sommets du cluster
        call aldyalc(m,nbs,flag,'ecrire fls flag')
        do i=1,nbs
          m(flag+i-1)=0
        enddo
        do i=1,nbeclu
          do k=1,nbside(typ(i))
            kk=m(clusom+(dim+1)*i-dim-1+k-1)
            m(flag+kk-1)=1  ! on flag les points
            if(kk.gt.nbs.or.kk.lt.1)then
              print*,'ERREUR 1 kk=',kk,' nbs=',nbs,' i=',i
            endif
          enddo
        enddo
        nbsclu=0
        do i=1,nbs
          if(m(flag+i-1).eq.1)then
            nbsclu=nbsclu+1
          endif
        enddo
        print*,'   nbsclu=',nbsclu
        if(nbsclu.le.0)then
          call aldydl(m,flag)
          call aldydl(m,clusom)
          call aldydl(m,clurefe)
          call aldydl(m,cluinite)
          call aldydl(m,clutyp)
          call aldydl(m,clureff)
          call aldydl(m,old)
          call aldydl(m,clu)
          return
        endif
        call aldyalc(m,dim*nbsclu,clucoor,'ecrire fls clucoor')  ! alloue coords pour un cluster
        call aldyalc(m,nbsclu,clurefs,'ecrire fls clurefs')      ! alloue refs pour un cluster
        call aldyalc(m,nbsclu,cluinits,'ecrire fls cluinits')    ! alloue inits pour un cluster
        nbsclu=1
        do i=1,nbs  ! mettre coors du cluster dans clucoor
          if(m(flag+i-1).ne.0)then
            do k=1,dim
              xm(clucoor+dim*nbsclu-dim+k-1)=coor(k,i)
              kk=dim*nbsclu-dim+k-1
              if(kk.gt.nbsclu*dim-1.or.kk.lt.0)then
                print*,'ERREUR kk=',kk,' nbsclu=',nbsclu,' i=',i
              endif
            enddo
            m(clurefs+nbsclu-1)=refs(i)
            m(cluinits+nbsclu-1)=nu_inits(i)
            m(flag+i-1)=nbsclu ! nouvelle adresse des coordonnees
            nbsclu=nbsclu+1
          endif
        enddo
        nbsclu=nbsclu-1

        do i=1,nbeclu  ! changement des adresses dans les elements du cluster
          do k=1,nbside(typ(i))
            kk=m(clusom+(dim+1)*i-dim-1+k-1)    ! numero de ppint
            m(clusom+(dim+1)*i-dim-1+k-1)=m(flag+kk-1)
            if(kk.gt.nbs.or.kk.lt.1)then
              print*,'ERREUR 2 kk=',kk,' nbs=',nbs,' i=',i
            endif
          enddo
        enddo
        
        nfac_fr=0
        do i1=1,nbeclu  ! pour touts les elements du cluster
          ii=m(cluinite+i1-1)  ! numero global de l'element
          do k =1,4  ! les 4 sommets du tetra  clusom(*,i1)  local
            ss(k)=m(clusom+4*(i1-1)+ k-1)
          enddo
          do k=1,nbside(typ(ii)) ! pour chaque faces
            j=abs(vois(k,ii))    ! voisin
            if(j.eq.0)then       ! face frontiere
              nfac_fr=nfac_fr+1  ! une face frontiere de plus
              do k1=1,3 ! pour les 3 sommets de la face k de clusom(*,i1)
                s=ss(nusf(k1,k))     ! un sommet de la face  frontiere
              enddo
            endif
          enddo
        enddo
c       ECRITURE    
        nndmx=max(nndmx,nbsclu)
        nntdmx=max(nntdmx,nbeclu)
        nnfdmx=max(nnfdmx,nfac_fr)
        write(nfic,*)nbsclu,nbeclu,nfac_fr
c     +                     ,' nb sommets, tetras, nb face_front'
        write(nfic,*) nbclu_vois(nbb)
c     +                     ,' clusters voisins'
        do i=1,nbclu_vois(nbb)   ! pour chaque cluster voisin
          write(nfic,*) clu_vois(i,nbb)
c     +                     ,' numero du cluster voisin'
          call aldyalc(m,nbsclu,ptinterf,'ecrire fls ptinterf')
          do k=1,nbsclu
            m(ptinterf+k-1)=0
          enddo
          do i1=1,nbeclu  ! pour touts les elements du cluster
            ii=m(cluinite+i1-1)  ! numero global de l'element
            do k =1,4  ! les 4 sommets du tetra  clusom(*,i1) local
              ss(k)=m(clusom+4*(i1-1)+ k-1)
            enddo
            do k=1,nbside(typ(ii)) ! pour chaque faces
              j=abs(vois(k,ii))    ! voisin
              if(j.ne.0)then
                if(cluster(j).eq.clu_vois(i,nbb))then  ! face interface
                  do k1=1,3 ! pour les 3 sommets de la face k de clusom(*,i1)
                    s=ss(nusf(k1,k))     ! un sommet de la face  frontaliere
                    m(ptinterf+s-1)= 1   ! marque le sommet frontalier
                  enddo
                endif
              endif
            enddo
          enddo
          nbinterf=0
          do k=1,nbsclu
            if(m(ptinterf+k-1).ne.0)then
              nbinterf=nbinterf+1
            endif
          enddo
          lgmx=max(lgmx,nbinterf)
          write(nfic,*)nbinterf
c     +                    ,' nombre de points interfaces'
          do k=1,nbsclu
            if(m(ptinterf+k-1).ne.0)then
              write(nfic,*)k 
c     +                    ,' numeros local des points interfaces'
            endif
          enddo
          call aldydl(m,ptinterf)
        enddo          
        do i=1,nbsclu
          write(nfic,*)  (xm(clucoor+3*(i-1)+k-1),k=1,3) ! les coordonnees
        enddo
        do i=1,nbeclu
          write(nfic,*) (m(clusom+4*(i-1)+k-1),k=1,4) ! les sommets des tetraedres
        enddo

        do i1=1,nbeclu  ! pour touts les elements du cluster
          ii=m(cluinite+i1-1)  ! numero global de l'element
          do k =1,4  ! les 4 sommets du tetra  som(*,ii)   global
c            ss(k)=som(k,ii)                 ! les 4 sommets du tetra  som(*,ii)   global
            ss(k)=m(clusom+4*(i1-1)+ k-1)    ! les 4 sommets du tetra  som(*,i1)   local
          enddo
          do k=1,nbside(typ(ii)) ! pour chaque faces
            j=abs(vois(k,ii))    ! voisin
            if(j.eq.0)then       ! k est face frontiere
              call dc_reff(reff(1,ii),refff)   ! decode les reff du tetraedre
              write(nfic,*)refff(6+k)
c     +                    ,'     ref face front'
              write(nfic,*)(ss(nusf(k1,k)),k1=1,3)
c     +                    ,'   face frontiere'
            endif
          enddo
        enddo

        write(nfic,'(10i7)') (m(cluinits+i-1),i=1,nbsclu) ! numero des points dans maillage initial
        close(nfic)            
c       ECRITURE de XXX.glob
        nfic = 13
        call trunit(nfic)
        print *,'nom du fichier FLS.glob des resultats: '
     $       ,nomfic(1:long)//'.glob'
        print*,'   nbcluster=',nbcluster,' nb=',nb
     +          ,' nbb=',nbb,' nuclu=',nuclu
        open(nfic,file=nomfic(1:long)//'.glob',form='FORMATTED' )
        write(nfic,*) 0 ,' idump'
        write(nfic,*) 0 ,' idump'
        write(nfic,*) 0 ,' iovl'
        write(nfic,*) nbcluster ,' nthd=   nombre de sous domains'
        write(nfic,*) nsglb ,' nombre global de points'
        write(nfic,*) ntglb ,' nombre global de tetras'
        write(nfic,*) nfcglb ,' nombre global de faces frontieres'
        write(nfic,*) nndmx ,'  nombre maxi de points pour 1 cluster'
        write(nfic,*) nntdmx ,' nombre maxi de tetra pour 1 cluster'
        write(nfic,*) nnfdmx 
     +            ,' nombre maxi de faces frontieres pour 1 cluster'
        write(nfic,*) lgmx ,' nombre maxi de points sur 1 interface'
        close(nfic)            

        call aldydl(m,flag)
        call aldydl(m,clucoor)
        call aldydl(m,cluinits)
        call aldydl(m,clurefs)
        call aldydl(m,clusom)
        call aldydl(m,clutyp)
        call aldydl(m,cluinite)
        call aldydl(m,clurefe)
        call aldydl(m,clureff)
      enddo
      call aldydl(m,old)
      call aldydl(m,clu)
      end
c--------------------------------------------------------------------------------------
      subroutine ecrire_sd(namfil,nbe,nbs,dim,coor,som,vois,typ
     +          ,cluster,nbcluster,refe,refs,reff
     +          ,clu_vois,nbclu_vois,nusd,nuclu)
      character*(*) namfil
      integer nbe,nbs,dim,nbcluster,nusd,nuclu
      integer som(dim+1,nbe),vois(dim+1,nbe),typ(nbe),cluster(nbe)
      integer refe(nbe),refs(nbs),reff(2,nbe)
      real coor(dim,nbs)
      integer clu_vois(nbcluster,nbcluster),nbclu_vois(nbcluster)
      include 'decomp_gros_param.ins'
      integer longg
      external longg
      integer nbside,subtyp
      external nbside,subtyp
        
      character*255 nomfic
      integer i,j,k,nfic,long,refff(10)
      real vol,volume4
      external volume4

      nomfic=namfil
      long=len(namfil)
      do i=long,1,-1
        if(nomfic(i:i).eq.'/')then
          do j=i,1,-1
            nomfic(j:j)=' '
          enddo
        endif
      enddo
2     continue
      i=index(nomfic,'.nopo')
      if(i.ne.0)then
        do j=i,long
          nomfic(j:j)=' '
        enddo
      endif
      long=longg(nomfic)
      write(nomfic(long+1:),'(i4.4)') nusd
      
c     calcul des clusters voisins des clusters
      do i=1,nbcluster
        do j=1,nbcluster
          clu_vois(j,i)=0
        enddo
      enddo
      do i=1,nbe
        do k=1,nbside(typ(i))
          j=abs(vois(k,i))
          if(j.ne.0)then
            if(cluster(i).ne.cluster(j))then
              clu_vois(cluster(j),cluster(i))=cluster(j) ! cluster(j) voisin de cluster(i)
            endif
          endif
        enddo
      enddo
      do i=1,nbcluster
        nbclu_vois(i)=nbcluster
        call compres0(clu_vois(1,i),nbclu_vois(i))
      enddo
      print*,'NUSD=',nusd,' NUCLU=',nuclu
      print*,' dim=',dim,' nbe=',nbe,' nbs=',nbs
      print*,' nbcluster=',nbcluster
     +            ,' [',nuclu,' ...',nuclu+nbcluster-1,']'
      do i=1,nbcluster
        print*,'      cluster',i+nuclu-1,' clusters voisins:'
     +         ,(clu_vois(k,i)+nuclu-1,k=1,nbclu_vois(i))
      enddo
      nfic = 13
      call trunit(nfic)
      print *,'nom du fichier SD des resultats: '
     +       ,nomfic(1:long+4),'.sd'
      open(nfic,file=nomfic(1:long+4)//'.sd',form='FORMATTED')
      write(nfic,*)dim,nbe,nbs,nbcluster,nuclu,nuclu+nbcluster-1
     +    ,' ''dim,nbe,nbs,nbcluster,[n1 ... n2]''' 
      print*,nbcluster,' clusters voisins des clusters'
      do i=1,nbcluster   
        write(nfic,*)i+nuclu-1,'   ',nbclu_vois(i),'  '
     +              ,(clu_vois(k,i)+nuclu-1,k=1,nbclu_vois(i))
      enddo
      print*,nbs,' coordonnees + refs'
      do i=1,nbs
        write(nfic,*)(coor(k,i),k=1,dim),'    ',refs(i)
      enddo
      print*,nbe,' elements + cluster + refe + reff'
      do i=1,nbe
        call dc_reff(reff(1,i),refff)
        if(dim.eq.2)then
          write(nfic,*)nbside(typ(i)),(som(k,i),k=1,nbside(typ(i)))
     +        ,'   ',cluster(i)+nuclu-1
     +        ,'   ',refe(i)
     +        ,'   ',(refff(k),k=1,3)   ! 3 aretes
        else
          if(nbside(typ(i)).eq.triangle)then
            write(nfic,*)nbside(typ(i)),(som(k,i),k=1,nbside(typ(i)))
     +        ,'   ',cluster(i)+nuclu-1
     +        ,'   ',refe(i)
     +        ,'   ',(refff(k),k=1,3)   ! 3 aretes
          else
            write(nfic,*)nbside(typ(i)),(som(k,i),k=1,nbside(typ(i)))
     +        ,'   ',cluster(i)+nuclu-1
     +        ,'   ',refe(i)
     +        ,'   ',(refff(k),k=1,6),'   ',(refff(k),k=7,10)  ! 6 aretes + 4 faces
c             verification signe
              vol=volume4(som(1,i),coor,nbs)
              if(vol.le.0.)then
                print*,i,' ERREUR simplex',(som(k,i),k=1,dim+1)
     +        ,' vol=',vol
              endif
          endif
        endif
      enddo
      print*,nbe,' voisins'
      do i=1,nbe
        write(nfic,*)(vois(k,i),k=1,nbside(typ(i)))
      enddo
      close(nfic)
      end
c--------------------------------------------------------------------------------------
      subroutine ecrire_nopo(namfil,nbe,nbs,dim,coor,som,typ,cluster
     +       ,nbelm,refe,refs,reff,nbcluster,nb
     +       ,wsolu,nu_inits,nu_inite)
      character*(*) namfil
      integer nbe,nbs,dim,nbcluster,nb
      integer som(dim+1,nbe),cluster(nbe),typ(nbe)
      integer nbelm(nbcluster),refe(nbe),refs(nbs),reff(2,nbe)
      real coor(dim,nbs)
      logical wsolu
      integer nu_inits(nbs),nu_inite(nbe)
      include 'decomp_gros_param.ins'
      integer longg
      external longg
      integer nbside,subtyp
      external nbside,subtyp
        
      character*255 nomfic
      integer i,ii,j,k,kk,work,clu,old,lwork,nfic,long,nbb
      integer clusom,clurefe,clurefs,clureff,clucoor,clutyp,nuclu,flag
      integer cluinits,cluinite,refff(10)
      integer nbeclu,nbsclu
       
      nomfic=namfil
      long=len(namfil)
      do i=long,1,-1
        if(nomfic(i:i).eq.'/')then
          do j=i,1,-1
            nomfic(j:j)=' '
          enddo
        endif
      enddo
2     continue
      i=index(nomfic,'.nopo')
      if(i.ne.0)then
        do j=i,long
          nomfic(j:j)=' '
        enddo
      endif
      long=longg(nomfic)

c     regroupe les elements de meme cluster
      call aldyalc(m,nbe,old,'ecrire nopo old')      ! tableau de travail 
      call aldyalc(m,nbe,clu,'ecrire nopo clu')      ! tableau de travail 
      do i=1,nbe
          m(clu+i-1)=cluster(i)
          m(old+i-1)=i
      enddo
      call heapi2(m(clu),m(old),nbe)  ! tri / numero de cluster

c     ecriture du nopo
      nuclu=0
      do nbb=nb,nb+nbcluster-1    ! pour tous les clusters
        nuclu=nuclu+1    ! numero du cluster
        write(nomfic(long+1:),'(i4.4)')nbb
        nfic = 13
        call trunit(nfic)
        print *,'nom du fichier NOPO des resultats: '
     $       ,nomfic(1:long+4),'.nopo'
        print*,'   nbcluster=',nbcluster,' nb=',nb
     +          ,' nbb=',nbb,' nuclu=',nuclu
        open(nfic,file=nomfic(1:long+4)//'.nopo',form='UNFORMATTED'
c       pour IBM
     +   )
c       pour APOLLO
c     +      ,recl=lbidon)

        nbeclu=1
        do ii=1,nbe 
          if(m(old+ii-1).gt.0)then  ! le sous domain considere
            if(m(clu+ii-1).eq.nuclu)then  ! le cluster considere
              nbeclu=nbeclu+1
            endif
          endif
        enddo
        nbeclu=nbeclu-1
        print*,'nbeclu=',nbeclu
        if(nbeclu.le.0)return
        call aldyalc(m,(dim+1)*nbeclu,clusom,'ecrire nopo clusom')  ! alloue elements pour un cluster
        call aldyalc(m,nbeclu,clurefe,'ecrire nopo clurefe')  ! alloue refe pour un cluster
        call aldyalc(m,nbeclu,cluinite,'ecrire nopo cluinite')  ! alloue inite pour un cluster
        call aldyalc(m,nbeclu,clutyp,'ecrire nopo clutyp')   ! alloue typ pour un cluster
        call aldyalc(m,2*nbeclu,clureff,'ecrire nopo clureff')  ! alloue reff pour un cluster
        nbeclu=1
        do ii=1,nbe  ! mettre som(old) dans clusom
          if(m(old+ii-1).gt.0)then  ! le sous domain considere
            if(m(clu+ii-1).eq.nuclu)then  ! le cluster considere
              i=m(old+ii-1)
              do k=1,nbside(typ(i))
                m(clusom+(dim+1)*nbeclu-dim-1+k-1)=som(k,i) ! on met les elements
              enddo
              m(clurefe+nbeclu-1)=refe(i) ! on met les refe
              m(cluinite+nbeclu-1)=nu_inite(i) ! on met les refe
              m(clutyp+nbeclu-1)=typ(i) ! on met les types
              do j=1,2
                m(clureff+2*(nbeclu-1)+j-1)=reff(j,i) ! on met les reff
              enddo
cx              print*,nbeclu,' som=',(som(k,i),k=1,nbside(typ(i)))
              nbeclu=nbeclu+1
            endif
          endif
        enddo
        nbeclu=nbeclu-1
c       fabrique des sommets du cluster
        call aldyalc(m,nbs,flag,'ecrire nopo flag')
        do i=1,nbs
          m(flag+i-1)=0
        enddo
        do i=1,nbeclu
          do k=1,nbside(typ(i))
            kk=m(clusom+(dim+1)*i-dim-1+k-1)
            m(flag+kk-1)=1  ! on flag les points
            if(kk.gt.nbs.or.kk.lt.1)then
              print*,'ERREUR 1 kk=',kk,' nbs=',nbs,' i=',i
            endif
          enddo
        enddo
        nbsclu=0
        do i=1,nbs
          if(m(flag+i-1).eq.1)then
            nbsclu=nbsclu+1
          endif
        enddo
        print*,' nbsclu=',nbsclu
        if(nbsclu.le.0)then
          call aldydl(m,flag)
          call aldydl(m,clusom)
          call aldydl(m,clurefe)
          call aldydl(m,cluinite)
          call aldydl(m,clutyp)
          call aldydl(m,clureff)
          call aldydl(m,old)
          call aldydl(m,clu)
          return
        endif
        call aldyalc(m,dim*nbsclu,clucoor,'ecrire nopo clucoor')  ! alloue coords pour un cluster
        call aldyalc(m,nbsclu,clurefs,'ecrire nopo clurefs')      ! alloue refs pour un cluster
        call aldyalc(m,nbsclu,cluinits,'ecrire nopo cluinits')      ! alloue inits pour un cluster
        nbsclu=1
        do i=1,nbs  ! mettre coors du cluster dans clucoor
          if(m(flag+i-1).ne.0)then
            do k=1,dim
              xm(clucoor+dim*nbsclu-dim+k-1)=coor(k,i)
              kk=dim*nbsclu-dim+k-1
              if(kk.gt.nbsclu*dim-1.or.kk.lt.0)then
                print*,'ERREUR kk=',kk,' nbsclu=',nbsclu,' i=',i
              endif
            enddo
            m(clurefs+nbsclu-1)=refs(i)
            m(cluinits+nbsclu-1)=nu_inits(i)
            m(flag+i-1)=nbsclu ! nouvelle adresse des coordonnees
            nbsclu=nbsclu+1
          endif
        enddo
        nbsclu=nbsclu-1

        do i=1,nbeclu  ! changement des adresses dans les elements du cluster
          do k=1,nbside(typ(i))
            kk=m(clusom+(dim+1)*i-dim-1+k-1)    ! numero de ppint
            m(clusom+(dim+1)*i-dim-1+k-1)=m(flag+kk-1)
            if(kk.gt.nbs.or.kk.lt.1)then
              print*,'ERREUR 2 kk=',kk,' nbs=',nbs,' i=',i
            endif
          enddo
        enddo

        call aldymx(m,lwork)           ! le plus grand tableau de libre
        print*,' le plus grand tableau de libre=',lwork
        lwork=lwork -8 -32
        call aldyalc(m,lwork,work,'ecrire nopo work')      ! tableau de travail 
        call initis(m(work),lwork,0,0) ! init allocateur MDF
        i=1
        call bdnopo(dim,m(work),xm(work),nbeclu,nbsclu,nfic,i
     +     ,xm(clucoor),m(clusom),m(clutyp)
     +     ,m(clurefe),m(clurefs),m(clureff),lwork,.true.)
        close(nfic)            

        if(wsolu)then ! si ecrirure des fichiers pour solutions associees
          nfic = 13
          call trunit(nfic)
          open(nfic,file=nomfic(1:long+4)//'.initial')
          write(nfic,*)nbb,nbsclu,nbeclu  
     +    ,'   ''numeros du cluster dans maillage initial, nbs, nbe '''
          write(nfic,'(20i7)')(m(cluinits+i-1),i=1,nbsclu)
          write(nfic,'(20i8)')(m(cluinite+i-1),i=1,nbeclu)
          close(nfic)            
        endif

        call aldydl(m,flag)
        call aldydl(m,clucoor)
        call aldydl(m,cluinits)
        call aldydl(m,clurefs)
        call aldydl(m,clusom)
        call aldydl(m,clutyp)
        call aldydl(m,cluinite)
        call aldydl(m,clurefe)
        call aldydl(m,clureff)
        call aldydl(m,work)
      enddo
      call aldydl(m,old)
      call aldydl(m,clu)
      end
c----------------------------------------------------------
      subroutine swappc(c1,c2,dim)
      integer dim
      integer c1(dim),c2(dim)

      integer m,i

      do i=1,dim
        m=c1(i)
        c1(i)=c2(i)
        c2(i)=m
      enddo
      end
c-----------------------------------------------------------------
      subroutine bdnopo(ndim,m,xm,ne,np,nfnopo,ninopo,pt,nsimp,typ
     +      ,refe,refs,reff,lmemory,existbd)
      save
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  but : construire une s.d. nopo
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  programmeur : plg
C  ............................................................
      integer lmemory
      integer m(lmemory),nsimp(ndim+1,ne),refe(ne),refs(np),reff(2,ne)
      integer typ(ne)
      real    xm(lmemory),pt(ndim,np)
      logical existbd
c-----------------------------------------------------------------------
      integer ia1,iadesc,ianofa,ianoff,ianofs,j,iacoor,nfnopo,ninopo
      integer ndim,iret,ne,np
C     
      integer nopo_typ,na,k,ns
      integer   quadrangle  ,tetraedre  ,triangle  ,segment    ! type des elements
      parameter(quadrangle=5,tetraedre=4,triangle=3,segment=2)
      integer nbside,subtyp
      external nbside,subtyp
       
      ns=typ(1)
      if(ndim.eq.3)then
        if(ns.eq.triangle)then
          CALL READRE(1,'DESC',IADESC,5*NE,M,IRET)
          nopo_typ=3  ! triangle
          na=3        ! nb aretes
        else
          CALL READRE(1,'DESC',IADESC,6*NE,M,IRET)
          nopo_typ=5  ! tetraedre
          na=6        ! nb aretes 
        endif
      else
        CALL READRE(1,'DESC',IADESC,5*NE,M,IRET)
        nopo_typ=3  ! triangle
        na=3        ! nb aretes
      endif
C      CALL PERMPO(NSIMP,PT,NE)
      DO  J=1,NE
        IA1 = IADESC + (nbside(ns)+2) * ( J - 1 )
        M(IA1    )  = nopo_typ
        M(IA1 + 1 ) = refe(j)   ! refe sous dom
        do k=1,nbside(ns)    ! pour tous les sommets
          M(IA1 + k+1 ) = NSIMP(k,J)
        enddo
      enddo
      CALL READRE(1,'NOFS',IANOFS,nbside(ns)*NE,M,IRET)
      CALL READRE(1,'NOFA',IANOFA,na*NE,M,IRET)
      CALL READRE(1,'NOFF',IANOFF,nbside(ns)*NE,M,IRET)
      CALL READRE(2,'COOR',IACOOR,ndim*NP,M,IRET)
      DO  J=1,nbside(ns)*NE
         M( IANOFS + J - 1 ) = 0
      enddo
      DO  J=1,na*NE
         M( IANOFA + J - 1 ) = 0
      enddo
      do  j=1,nbside(ns)*ne
        m( ianoff + j - 1 ) = 0
      enddo
      call refnopo(ne,np,ndim,na,nbside(ns),m(ianofs),m(ianofa)
     +              ,m(ianoff),typ,refs,reff,nsimp)
      DO 5 J=1,NP
         do k=1,ndim
           XM( IACOOR + ndim * ( J - 1 ) + k-1    ) = pt(k,J)
         enddo
    5 CONTINUE
      NINOPO = 0
      CALL CONOPO(M,M,NDIM,NE,NP,IADESC,IANOFS,IANOFA,IANOFF,IACOOR,
     &            NFNOPO,NINOPO)
      end
c-----------------------------------------------------------------------
      subroutine refnopo(ne,np,dim,na,ns,nofs,nofa,noff,typ,refs
     +          ,reff,elm)
c     cree des ref pour nopo
      integer ne,np,dim,na,ns
      integer nofs(ns,ne),nofa(na,ne),noff(ns,ne)
      integer refs(np),elm(dim+1,ne),reff(2,ne),typ(ne)
c-----------------------------------------------------------------------
      include 'decomp_gros_param.ins'
      integer i,j,k,nofaa(6),nofff(4),refff(10)
      integer sf(4)      ! correspondance numero sommet, numero face
      integer as2(2,6)   ! correspondance numero arete,  2 numero sommets 
      integer fs3(3,4)   ! correspondance numero face,  3 numero sommets 
      integer aa(6)      ! corespondance arete msh3 arete mdf

      data aa/1,3,4,2,5,6/ 
      data sf/4,2,3,1/
      data as2/1,2, 2,3, 3,1, 1,4, 2,4, 3,4/
      data fs3/1,2,3, 1,3,4, 1,2,4, 2,3,4/
      
      print*,'REFNOPO'
      do i=1,ne   ! pour chaque tetraedre 
        do k=1,na
          nofaa(k)=0
        enddo
        do k=1,4
          nofff(k)=0
        enddo
        do k=1,ns ! pour chaque sommet 
          nofs(k,i)=refs(elm(k,i))     ! on reporte le nuref des sommets 
        enddo
        call dc_reff(reff(1,i),refff)
        if(dim.eq.2)then
          j=0
          do k=1,na                 ! ref aretes
            j=j+1
            nofaa(k)=refff(j)
            nofa(k,i)=refff(j)
          enddo
        elseif(ns.eq.triangle)then
          j=0
          do k=1,na                 ! ref aretes
            j=j+1
            nofaa(k)=refff(j)
            nofa(k,i)=refff(j)
          enddo
        else
          do k=1,na               ! ref aretes   
            nofaa(k)=refff(k)
          enddo
          do k=1,dim+1            ! ref faces      
            nofff(k)=refff(k+6)
          enddo
          do k=1,na ! on passe en format modulef 
            nofa(aa(k),i)=nofaa(k)
          enddo
          do k=1,dim+1 ! on passe en format modulef 
            noff(sf(k),i)=nofff(k)
          enddo
        endif
c        print*,i,' REFNOPO  NOFA',(nofa(k,i),k=1,na) ,' refff',refff
      enddo
      end
c=============================================================================
      subroutine inertie_mat(dimm,p,w,n,mat,vct,val,g)
c     en ENTREE:
      integer dimm,n
      real p(dimm,n)                    ! coordonnees des points
      real w(n)                         ! poids des points
c     en SORTIE:
      double precision mat(dimm,dimm)   ! matrice d'inertie
      double precision vct(dimm,dimm)   ! axes d'inerties: vecteurs propres de la matrice d'inertie
      double precision val(dimm)        ! valeurs propres de la matrice d'inertie
      double precision g(dimm)          ! centre de gravite

      double precision d(0:3),t(7),ww,v(2)
      integer i,j,k,ires
      integer next31(3),next32(3),next21(2)
      data next31/2,3,1/
      data next32/3,1,2/
      data next21/2,1/
      
      do k=1,dimm
        g(k)=0.
        val(k)=0.
        do i=1,dimm
          mat(i,k)=0.
          vct(i,k)=0.
        enddo
      enddo
      ww=0.
      do i=1,n
        ww=ww+w(i)
      enddo
      do k=1,dimm
        do i=1,n
          g(k)=g(k)+w(i)*p(k,i)
        enddo
      enddo
      do k=1,dimm
        g(k)=g(k)/ww
      enddo

      do i=1,n
        do k=1,dimm
          d(k)=p(k,i)-g(k)
        enddo
        if(dimm.eq.3)then
          do k=1,dimm
            mat(k,k)=mat(k,k)+w(i)*(d(next31(k))**2+d(next32(k))**2)
          enddo
        else
          do k=1,dimm
            mat(k,k)=mat(k,k)+w(i)*d(next21(k))**2
          enddo
        endif
        do j=1,dimm
          do k=j+1,dimm
            mat(k,j)=mat(k,j)-w(i)*d(j)*d(k)
          enddo
        enddo
      enddo
      do j=1,dimm
        do k=j+1,dimm
          mat(j,k)=mat(k,j)
        enddo
      enddo
       

      k=0
      do i=1,dimm
        do j=1,i
          k=k+1
          t(k)=mat(i,j)
        enddo
      enddo
      if(dimm.eq.3)then
c       valeurs propres
        call vam3dd(t,val,ires)
        if(ires.ne.0)return
c       vecteurs propres
        call vpm3dd(t,val,vct,ires)
      else
        t(4)=t(2)
c       valeurs et vecteurs propres
        call vpm2dd(t,val(1),val(2),v(1),v(2),ires)
        if(ires.ne.0)return
        ww=sqrt(v(1)**2 + v(2)**2)
        v(1)=v(1)/ww
        v(2)=v(2)/ww
        if( abs(val(1)) .gt. abs(val(2)) )then
          if(v(1).lt.0.)then
            v(1)=-v(1)
            v(2)=-v(2)
          endif
          vct(1,1)=v(1)
          vct(2,1)=v(2)
          vct(1,2)=-v(2)
          vct(2,2)=v(1)
        else
          if(v(2).lt.0.)then
            v(1)=-v(1)
            v(2)=-v(2)
          endif
          vct(1,1)=v(2)
          vct(2,1)=-v(1)
          vct(1,2)=v(1)
          vct(2,2)=v(2)
        endif
      endif
      end
c=============================================================================
      subroutine inv_transformation(dimm,p,nbs,vct,g)
      integer dimm,nbs
      real p(dimm,nbs)
      double precision vct(dimm,dimm),g(dimm)

      integer i,j
      
      print*,'inv_transformation nbs=',nbs 
      do i=1,nbs
        call dtrsfo(dimm,p(1,i),vct)
      enddo
      do j=1,dimm
        do i=1,nbs
          p(j,i)=p(j,i)+g(j)
        enddo
      enddo
      end
c=============================================================================
      subroutine transformation(dimm,p,nbs,vct,g)
      integer dimm,nbs
      real p(dimm,nbs)
      double precision vct(dimm,dimm),g(dimm)

      integer i,j
      double precision x3mat(3,3),x2mat(2,2)
       
      do j=1,dimm
        do i=1,nbs
          p(j,i)=p(j,i)-g(j)
        enddo
      enddo
      if(dimm.eq.3)then
        do j=1,dimm
          do i=1,dimm
            x3mat(i,j)=vct(j,i)
          enddo
        enddo
        do i=1,nbs
          call dtrsfo(dimm,p(1,i),x3mat)
        enddo
      else
        do j=1,dimm
          do i=1,dimm
            x2mat(i,j)=vct(j,i)
          enddo
        enddo
        do i=1,nbs
          call dtrsfo(dimm,p(1,i),x2mat)
        enddo
      endif
      end
c=============================================================================
      subroutine  dtrsfo(dimm,pt,mat)
      integer dimm
      double precision mat(dimm,dimm)
      real pt(dimm)
c  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++f3bi+
c  but :  multiplie le vecteur pt(dimm) par la matrice mat(dimm,dimm)
c  ---    pt = pt * mat
c  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

      double precision ptp(3)
      integer k,l
c
      do k=1,dimm
        ptp(k)=0.
        do l=1,dimm
          ptp(k)=ptp(k)+mat(k,l)*pt(l)
        enddo
      enddo
      do l=1,dimm
        pt(l)=ptp(l)
      enddo
      end



ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
      subroutine bblocs2(points,n,dimm,bary,nbelm,nbcluster
     +          ,cluster,poids)
      integer n,nbcluster,dimm
      integer cluster(n),nbelm(nbcluster)
      real points(dimm,n),bary(dimm,nbcluster),poids(n)
c    
c     en entree n points x,y,z
c               et nbcluster = nombre de cluster desires
c     en sortie les nbcluster clusters trouves  bary(dimm,*)
c               cluster(i) pointe sur le cluster auquel 
c                  le point point(dimm,i) appartient
c
c           
      include 'decomp_gros_param.ins'
        
      integer precision
      parameter(precision=2**16)
      integer nbbloc
      integer w,histo(0:precision)
      save histo
      integer i,j,k,kk,l,nb,dmax,next,cut,limit,n1,n2
      integer bar
      integer tete(mxcluster)
      integer decoup(mxcluster)
      double precision ext(2),dd,lamdba
      double precision mat(3,3)   ! matrice d'inertie
      double precision vct3(3,3)   ! axes d'inerties: vecteurs propres de la matrice d'inertie
      double precision vct2(2,2)   ! axes d'inerties: vecteurs propres de la matrice d'inertie
      double precision vctp(3)
      double precision val(3)        ! valeurs propres de la matrice d'inertie
      double precision g(3)          ! centre de gravite
c
c
      call wchars('                         blocs2')
c
      if(nbcluster.gt.mxcluster)then
        call wchari(nbcluster,
     +   ' BBLOC2: LE NOMBRE DE CLUSTERS DEMANDE EST TROP GRAND')
        return
      elseif(n.le.nbcluster)then
        call wchari(nbcluster,
     +             'clusters sont demandes, et on a seulement')
        call wchari(n,' elements ?')
        do i=1,n
          do kk=1,dimm
            bary(kk,i)=points(kk,i)
          enddo
          cluster(i)=i
          nbelm(i)=1
        enddo
        do i=n+1,nbcluster
          do kk=1,dimm
            bary(kk,i)=0.
          enddo
          cluster(i)=i
          nbelm(i)=0
        enddo
        return
      endif
c     
c     initialisation du chainage pour bloc 1
      nbbloc=1
      tete(nbbloc)=0
      nbelm(nbbloc)=n
      decoup(nbbloc)=nbcluster   ! on doit le decouper en nbcluster
      do i=1,n
        cluster(i)=tete(nbbloc)  ! chaine sur la tete
        tete(nbbloc)=i
      enddo
 
      cut=1
202   continue
      if(decoup(cut).ne.1)then  ! on doit couper ce bloc
cx        print*,'division du bloc',cut,' le plus grand',nbelm(cut)
        if(dimm.eq.2)then
          call inertie_mat2(dimm,tete(cut),nbelm(cut),points
     +                   ,cluster,n,mat,vct2,val,g)
        else
          call inertie_mat2(dimm,tete(cut),nbelm(cut),points
     +                   ,cluster,n,mat,vct3,val,g)
        endif
c       recherche de la plus grande dimention dmax du bloc cut
        dd=val(1)
        dmax=1
        do kk=2,dimm
          if(val(kk).lt.dd)then    ! la + petite valeurs propre
            dd=val(kk)
            dmax=kk    ! dmax=indice de la + grande dimention
          endif
        enddo     
        if(dimm.eq.2)then  ! vecteur propre dmax
          do k=1,dimm
            vctp(k)=vct2(k,dmax)
          enddo
        else
          do k=1,dimm
            vctp(k)=vct3(k,dmax)
          enddo
        endif
cx        print*,' DMAX=',dmax,' val=',(val(k),k=1,dimm)
        ext(1)=infini
        ext(2)=-infini
        j=tete(cut)
        do while(j.gt.0)
          lamdba=0.
          do k=1,dimm
            lamdba=lamdba+ (points(k,j)-g(k))*vctp(k)  ! projection du point sur le vecteur propre dmax
          enddo
          ext(1)=min(ext(1),lamdba)     ! extrema selon le vecteur dmax
          ext(2)=max(ext(2),lamdba)
          j=cluster(j)
        enddo
c       calcul de l'histogramme de ce bloc
        do k=0,precision
          histo(k)=0
        enddo
        j=tete(cut)
        do while(j.gt.0)
          lamdba=0.
          do k=1,dimm
            lamdba=lamdba+ (points(k,j)-g(k))*vctp(k)  ! projection du point sur le vecteur propre dmax
          enddo
          kk=precision*(lamdba-ext(1))/(ext(2)-ext(1))
          histo(kk)=histo(kk)+1
          j=cluster(j)
        enddo
c       division du bloc suivant l'histogramme en proportion 
        n1=decoup(cut)/2
        n2=decoup(cut)-n1
        w=0
        do limit=0,precision
          if(w .ge.n1*nbelm(cut)/(n1+n2))then
            goto 5    ! coupe l'histo en proportionellement a n1 et n2
          endif
          w=w+histo(limit)
        enddo
        print*,'BBLOC2:ERREUR: ON N''ARRIVE PAS A COUPER???'
     +        ,' n1=',n1,' n2=',n2,' nbelm=',nbelm(cut)
        stop
5       continue
cx        print*,' on coupe en ',limit,' <=',precision,' n1=',n1,' n2=',n2
c       reinitialisation des parametres du bloc divise
        nbbloc=nbbloc+1   ! creation d'un nouveau bloc
c       mise a jour des chainages
c       recompactage des blocs eclates
        j=tete(cut)
        tete(cut)=0
        nbelm(cut)=0
        decoup(cut)=n1
        tete(nbbloc)=0
        nbelm(nbbloc)=0
        decoup(nbbloc)=n2
        do while(j.ne.0)        ! parcour des anciens elements du bloc i
          next=cluster(j)
          lamdba=0.
          do k=1,dimm
            lamdba=lamdba+ (points(k,j)-g(k))*vctp(k)  ! projection du point sur le vecteur propre dmax
          enddo
          bar=precision*(lamdba-ext(1))/(ext(2)-ext(1))
          if(bar.ge.limit)then   ! appartient au bloc nbbloc
            cluster(j)=tete(nbbloc)
            tete(nbbloc)=j
            nbelm(nbbloc)=nbelm(nbbloc)+1
          else              ! appartient au bloc cut
            cluster(j)=tete(cut)
            tete(cut)=j
            nbelm(cut)=nbelm(cut)+1
          endif
          j=next
        enddo
cx        print*,' cut=',cut,' nbelm=',nbelm(cut),' n1=',n1,' n2=',n2
cx        print*,' nbbloc=',nbbloc,' nbelm=',nbelm(nbbloc)
        goto 202
      elseif(cut.lt.nbcluster)then
        cut=cut+1
        goto 202
      endif
cx      print*,' CUT=',cut,' nbbloc=',nbbloc,' nbcluster=',nbcluster

c     affectation aux barycentres
      do i=1,nbcluster
        j=tete(i)
        do while(j.ne.0)
          k=j
          j=cluster(j)
          cluster(k)=i
        enddo
      enddo
c     calcul des barycentres
      call qnubary(points,n,dimm,bary,poids,nbelm,nbcluster
     +          ,cluster)
      end
c===================================================================
      subroutine inertie_mat2(dimm,tete,nb,p,cluster,n,mat,vct,val,g)
c     en ENTREE:
      integer dimm,n,tete,nb  ! nb nombre de points du cluster
      real p(dimm,n)                    ! coordonnees des points
      integer cluster(n)
c     en SORTIE:
      double precision mat(dimm,dimm)   ! matrice d'inertie
      double precision vct(dimm,dimm)   ! axes d'inerties: vecteurs propres de la matrice d'inertie
      double precision val(dimm)        ! valeurs propres de la matrice d'inertie
      double precision g(dimm)          ! centre de gravite

      double precision d(0:3),t(7),v(2),ww
      integer i,j,k,ires
      integer next31(3),next32(3),next21(2)
      data next31/2,3,1/
      data next32/3,1,2/
      data next21/2,1/
      
      do k=1,dimm
        g(k)=0.
        val(k)=1.
        do i=1,dimm  
          mat(i,k)=0.d0
          if(i.eq.k)then
            vct(i,k)=1.d0
          else
            vct(i,k)=0.d0
          endif
        enddo
      enddo
      
      i=tete
      do while(i.gt.0)
        do k=1,dimm
          g(k)=g(k)+p(k,i)
        enddo
        i=cluster(i)
      enddo
      do k=1,dimm
        g(k)=g(k)/nb
      enddo
      
      i=tete
      do while(i.gt.0)
        do k=1,dimm
          d(k)=p(k,i)-g(k)
        enddo
        if(dimm.eq.3)then
          do k=1,dimm
            mat(k,k)=mat(k,k)+(d(next31(k))**2+d(next32(k))**2)
          enddo
        else
          do k=1,dimm
            mat(k,k)=mat(k,k)+d(next21(k))**2
          enddo
        endif
        do j=1,dimm
          do k=j+1,dimm
            mat(k,j)=mat(k,j)-d(j)*d(k)
          enddo
        enddo
        i=cluster(i)
      enddo
      do j=1,dimm
        do k=j+1,dimm
          mat(j,k)=mat(k,j)
        enddo
      enddo
       

      k=0
      do i=1,dimm
        do j=1,i
          k=k+1
          t(k)=mat(i,j)
        enddo
      enddo
      if(dimm.eq.3)then
c       valeurs propres
        call vam3dd(t,val,ires)
        if(ires.ne.0)return
c       vecteurs propres
        call vpm3dd(t,val,vct,ires)
      else
        t(4)=t(2)
c       valeurs et vecteurs propres
        call vpm2dd(t,val(1),val(2),v(1),v(2),ires)
        if(ires.ne.0)then
          print*,'Pb valeur propres t=',t
          return
        endif
        ww=sqrt(v(1)**2 + v(2)**2)
        v(1)=v(1)/ww
        v(2)=v(2)/ww
        if( abs(val(1)) .gt. abs(val(2)) )then
          if(v(1).lt.0.)then
            v(1)=-v(1)
            v(2)=-v(2)
          endif
          vct(1,1)=v(1)
          vct(2,1)=v(2)
          vct(1,2)=-v(2)
          vct(2,2)=v(1)
        else
          if(v(2).lt.0.)then
            v(1)=-v(1)
            v(2)=-v(2)
          endif
          vct(1,1)=v(2)
          vct(2,1)=-v(1)
          vct(1,2)=v(1)
          vct(2,2)=v(2)
        endif
      endif
cx      end
cx
cxc===================================================================
cx      subroutine carree(dim,nbs,coor,coefs,nbcluster)
cx      integer dim,nbs,nbcluster
cx      real coor(dim,nbs),coefs(2,3)
cx                        
cx      integer i,k,kp1
cx      real ext(2,3),dt(3),rap
cx      logical deform
cx
cx      do i=1,3
cx        ext(1,i)=-1.e+30
cx        ext(2,i)=1.e+30
cx      enddo
cx      deform=.false.
cx      rap=max(16.,nbcluster)
cx      rap=1.e+5
cx      do k=1,dim
cx        coefs(1,k)=1.
cx        coefs(2,k)=0.
cx      enddo
cx      do i=1,nbs
cx        do k=1,dim
cx          ext(1,k)=max(ext(1,k),coor(k,i))
cx          ext(2,k)=min(ext(2,k),coor(k,i))
cx        enddo
cx      enddo
cx      do k=1,dim
cx        dt(k)=ext(1,k)-ext(2,k)
cx      enddo
cx
cxc1     continue
cx      do k=1,dim
cx        kp1=mod(k,dim)+1
cx        if(dt(k)/dt(kp1).gt.rap)then
cx          deform=.true.
cxc          dt(kp1)=dt(k)/rap
cx          coefs(1,kp1)=coefs(1,kp1)*dt(k)/(rap*dt(kp1))
cxc          goto 1
cx        endif
cx      enddo
cx      print*,' Coefs=',('(',coefs(1,k),coefs(2,k),')',k=1,dim)
cx      if(.not.deform)then
cx        return
cx      endif
cx      print*,' extremas avant',('(',ext(2,k),ext(1,k),')',k=1,dim)
cx      do i=1,nbs
cx        do k=1,dim
cx          coor(k,i)=coefs(1,k)*coor(k,i)+coefs(2,k)
cx        enddo
cx      enddo
cx      do i=1,3
cx        ext(1,i)=-1.e+30
cx        ext(2,i)=1.e+30
cx      enddo
cx      do i=1,nbs
cx        do k=1,dim
cx          ext(1,k)=max(ext(1,k),coor(k,i))
cx          ext(2,k)=min(ext(2,k),coor(k,i))
cx        enddo
cx      enddo
cx      print*,' extremas apres',('(',ext(2,k),ext(1,k),')',k=1,dim)
cx      end
cx
cxc===================================================================
cx      subroutine de_carree(dim,nbs,coor,coefs)
cx      integer dim,nbs
cx      real coor(dim,nbs),coefs(2,3)
cx                        
cx      integer i,k
cx      real ext(2,3)
cx
cx      do i=1,nbs
cx        do k=1,dim
cx          coor(k,i)=(coor(k,i)-coefs(2,k))/coefs(1,k)
cx        enddo
cx      enddo
cx      do i=1,3
cx        ext(1,i)=-1.e+30
cx        ext(2,i)=1.e+30
cx      enddo
cx      do i=1,nbs
cx        do k=1,dim
cx          ext(1,k)=max(ext(1,k),coor(k,i))
cx          ext(2,k)=min(ext(2,k),coor(k,i))
cx        enddo
cx      enddo
cx      print*,' extremas apres de_carree'
      end

