      subroutine ecr_msh3(typob,dimob,nbs,nbe,coor,som,typ,vois
     +       ,refe,refs,reff,name_out,skin,m,bin)
      character*4 typob
      integer dimob,nbs,nbe
      real coor(dimob,nbs)
      integer som(4,nbe),vois(4,nbe),typ(nbe),refe(nbe),reff(2,nbe)
      integer refs(nbs)
      character*(*) name_out
      logical skin,bin
      integer m(*)
      include 'ppyg_typ.ins'

      integer i,j,k,l_out,nfic1,nfic2,nfic3,nbfac,refff(10),tag,nbs_init
      integer ns,icube,nbbli,nbele,loele,nbelef,loelef
      integer nbpoi,lopoi,nbpoif,lopoif
      integer seuil,ideb,ifin
      integer tagp,status
      logical pack_fr
      character*255 nomout
      integer nusf(3,4) ! numero des 3 sommets d'une face 
      integer nua(3,4)  ! numero des 3 aretes d'une face 
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data nua/ 4,5,6, 6,3,2, 1,3,5, 4,2,1/
      
      l_out = len(name_out)
      nomout=name_out(1:l_out)

      print*,'ECR_msh3 "',dimob,',',typob,'" skin',skin
     +      ,' SUR    "',nomout(1:l_out),'.noboite"'
      if(dimob.ne.3  .or. skin)then
        print*,'Ecriture impossible de "',nomout(1:l_out)               #FR
     +      ,'.noboite"   car dimobj=',dimob,' et skin=',skin           #FR
c       print*,'Impossible write of "',nomout(1:l_out)                  #GB
c    +      ,'.noboite"   because dimobj=',dimob,' and skin=',skin      #GB
        print*,'  need: dimob=3  &  no skin'
        return
      endif 

      call trunit(nfic1)     ! pour les points 
      call ouvrir(nfic1,nomout(1:l_out)//'.points'                       
     +        ,'FORMATTED',0,status)
      if(status.ne.0)then
        print*,'ECR_msh3  ERREUR SUR OPEN de "'                         #FR
c       print*,'ECR_msh3  ERROR WHILE OPENNING  "'                      #GB
     +                    ,nomout(1:l_out)//'.points','"'
        return
      endif

      call trunit(nfic2)     ! pour les faces 
      call ouvrir(nfic2,nomout(1:l_out)//'.faces'                       
     +        ,'FORMATTED',0,status)
      if(status.ne.0)then
        print*,'ECR_msh3  ERREUR SUR OPEN de "'                         #FR
c       print*,'ECR_msh3  ERROR WHILE OPENNING  "'                      #GB
     +                    ,nomout(1:l_out)//'.faces','"'
        return
      endif  

      call trunit(nfic3)     ! pour les noboite 
      if(bin)then
        call ouvrir(nfic3,nomout(1:l_out)//'.noboiteb'                       
     +        ,'UNFORMATTED',0,status)
      else
        call ouvrir(nfic3,nomout(1:l_out)//'.noboite'                       
     +        ,'FORMATTED',0,status)
      endif
      if(status.ne.0)then
        print*,'ECR_msh3  ERREUR SUR OPEN de "'                         #FR
c       print*,'ECR_msh3  ERROR WHILE OPENNING  "'                      #GB
     +                    ,nomout(1:l_out)//'.noboite','"'
        return
      endif


c     comptage des faces frontieres
      tag=0
      tagp=0
      call aldyalc(m,nbe,tag,'ECR_msh3 tag')  ! tag des elements
        if(tag.eq.0)goto 999
      call aldyalc(m,nbs,tagp,'ECR_msh3 tag')  ! tag des points
        if(tagp.eq.0)goto 999
      do i=1,nbe
        m(tag+i-1)=0
      enddo
      do i=1,nbs
        m(tagp+i-1)=0
      enddo
      nbfac=0
      do i=1,nbe
        if(m(tag+i-1) .lt. 1)then
          m(tag+i-1)=1
          do k=1,4
            if(vois(k,i).eq.0)then
              nbfac=nbfac+1
              do j=1,3
                m(tagp+som(nusf(j,k),i)-1)=1 ! point sur peau
              enddo
            elseif(refe(abs(vois(k,i))) .ne. refe(i))then
              nbfac=nbfac+1
              do j=1,3
                m(tagp+som(nusf(j,k),i)-1)=1 ! point sur peau
              enddo
            endif
          enddo
        endif
      enddo

      nbs_init=0
      pack_fr=.true.
      do i=1,nbs
        if(m(tagp+i-1) .ne.0)then
          nbs_init=nbs_init+1
          m(tagp+i-1)=nbs_init   ! pour renumerotation des sommets des faces
          if(nbs_init .ne. i)then
            print*
     +      ,'ATTENTION: Les points frontaliers ne sont pas compacts'
     +               ,i,' -->',nbs_init
            pack_fr=.false.
          endif
        endif
      enddo
      if(pack_fr)then
        print*,'OK: Les points frontaliers sont compacts'
      endif
      write(nfic1,*)nbs_init            ! xxx.points
      do i=1,nbs
        if(m(tagp+i-1) .ne. 0)then
          write(nfic1,*)(coor(k,i),k=1,3),refs(i)
        endif
      enddo
      close(nfic1)

      write(nfic2,*)nbfac      ! nombre de faces    xxx.faces
      do i=1,nbe
        if(m(tag+i-1) .lt. 2)then
          m(tag+i-1)=2
          do k=1,4
            if(vois(k,i).eq.0)then
              call dc_reff(reff(1,i),refff)
              write(nfic2,*)3,(m(tagp+som(nusf(j,k),i)-1),j=1,3)    ! sommets de la face
     +             ,refff(6+k), (refff(nua(j,k)),j=1,3)     ! refs des 3 aretes
            elseif(refe(abs(vois(k,i))) .ne. refe(i))then
              call dc_reff(reff(1,i),refff)
              write(nfic2,*)3,(m(tagp+som(nusf(j,k),i)-1),j=1,3)    ! sommets de la face
     +             ,refff(6+k), (refff(nua(j,k)),j=1,3)     ! refs des 3 aretes
            endif
          enddo
        endif
      enddo
      close(nfic2)

      call aldydl(m,tag)
      call aldydl(m,tagp)


      if(bin)then
        ns=4
        seuil=12*16384
        icube=0
        nbbli=-1  ! on ne sait pas quelle valeur lui donner
        if(nbe.le.seuil)then
           nbele=1
           loele=ns*nbe
           nbelef=0
           loelef=0
           nbpoi=1
           lopoi=3*nbs
           nbpoif=0
           lopoif=0
        else
           nbele=ns*nbe/seuil
           loele=seuil
           nbelef=1
           loelef=ns*nbe-seuil*nbele
           nbpoi=3*nbs/seuil
           lopoi=seuil
           nbpoif=1
           lopoif=3*nbs-seuil*nbpoi
        endif
        write(nfic3) nbe, nbs, nbs_init,icube,nbbli     ! xxx.noboiteb
     +             ,nbele,loele,nbelef,loelef
     +             ,nbpoi,lopoi,nbpoif,lopoif
c        print*,'ecrire', nbe, nbs, nbs_init,icube,nbbli     ! xxx.noboiteb
c     +             ,nbele,loele,nbelef,loelef
c     +             ,nbpoi,lopoi,nbpoif,lopoif
        ideb=1
        ifin=loele/ns
        do i=1,nbele
c           print*,' ideb=',ideb,' ifin=',ifin,' nbele=',nbele,' ns=',ns
c     +           ,' loele=',loele
           write(nfic3) ((som(k,j),k=1,4),j=ideb,ifin)
           ideb=ideb+loele/ns
           ifin=ifin+loele/ns
        enddo
        if(nbelef.ne.0)then
           ifin=ideb+loelef/ns-1
           write(nfic3) ((som(k,j),k=1,4),j=ideb,ifin)
        endif
        ideb=1
        ifin=lopoi/3
        do i=1,nbpoi
c          print*,' ideb=',ideb,' ifin=',ifin,' nbpoi=',nbpoi
c     +                   ,' lopoi=',lopoi
          write(nfic3)((coor(k,j),k=1,3),j=ideb,ifin)
          ideb=ideb+lopoi/3
          ifin=ifin+lopoi/3
        enddo
        if(nbpoif.ne.0)then
          ifin=ideb+lopoif/3-1
          write(nfic3)((coor(k,j),k=1,3),j=ideb,ifin)
        endif
        write(nfic3) 0.    ! bidon
c        write(nfic3)((som(k,i),k=1,4),i=1,nbe)
c        write(nfic3)((coor(k,i),k=1,3),i=1,nbs)
      else
        write(nfic3,*) nbe, nbs, nbs_init, 0,0     ! xxx.noboite
        do i=1,nbe
          write(nfic3,*)(som(k,i),k=1,4)
        enddo
        do i=1,nbs
           write(nfic3,*)(coor(k,i),k=1,3)
        enddo
      endif
      close(nfic3)

      return

999   continue
      print*,'ECR_msh3 :ERREUR ALLOCATION'                              #FR
c     print*,'ECR_msh3 :ERROR WHILE ALLOCATE'                           #GB
      if(tag.gt.0)call aldydl(m,tag)
      if(tagp.gt.0)call aldydl(m,tagp)
      close(nfic1)
      close(nfic2)
      close(nfic3)
      end
