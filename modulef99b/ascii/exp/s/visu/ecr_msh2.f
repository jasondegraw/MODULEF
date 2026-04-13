      subroutine ecr_msh2(typob,dimob,nbs,nbe,coord,som,typ,vois
     +       ,refe,refs,reff,flg,name_out,skin,m)
      character*4 typob
      integer dimob,nbs,nbe
      real coord(dimob,nbs)
      integer som(4,nbe),vois(4,nbe),typ(nbe),refe(nbe),reff(2,nbe)
      integer flg(nbe)
      integer refs(nbs)
      character*(*) name_out
      logical skin
      integer m(*)
      include 'td2d.ins'
      integer getbit
      external getbit
c=====================================================================
      integer i,j,k,l_out,nfic1,nfic2,nbfac,refff(10),tag,nbs_init
      integer tagp,status
      character*255 nomout
      integer nusf(3,4) ! numero des 3 sommets d'une face 
      integer nua(3,4)  ! numero des 3 aretes d'une face 
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data nua/ 4,5,6, 6,3,2, 1,3,5, 4,2,1/
      
      l_out = len(name_out)
      nomout=name_out(1:l_out)

      print*,'ECR_msh2 SKIN "',dimob,',',typob,'" skin',skin
     +      ,' SUR    "',nomout(1:l_out),'.points"'
      if(dimob.ne.3 .or. .not. skin)then
        print*,'Ecriture impossible de "',nomout(1:l_out)               #FR
     +      ,'.points"   car dimobj=',dimob,' et skin=',skin            #FR
c       print*,'Impossible write of "',nomout(1:l_out)                  #GB
c    +      ,'.points"   because dimobj=',dimob,' and skin=',skin       #GB
        print*,'  need: dimob=3 & skin'
        return
      endif 

      call trunit(nfic1)     ! pour les points 
      call ouvrir(nfic1,nomout(1:l_out)//'.points'                       
     +        ,'FORMATTED',0,status)
      if(status.ne.0)then
        print*,'ECR_msh2  ERREUR SUR OPEN de "'                         #FR
c       print*,'ECR_msh2  ERROR WHILE OPENNING  "'                      #GB
     +                    ,nomout(1:l_out)//'.points','"'
        return
      endif

      call trunit(nfic2)     ! pour les faces 
      call ouvrir(nfic2,nomout(1:l_out)//'.faces'                       
     +        ,'FORMATTED',0,status)
      if(status.ne.0)then
        print*,'ECR_msh2  ERREUR SUR OPEN de "'                         #FR
c       print*,'ECR_msh2  ERROR WHILE OPENNING  "'                      #GB
     +                    ,nomout(1:l_out)//'.faces','"'
        close(nfic1)
        return
      endif  


c     comptage des faces frontieres
      tag=0
      tagp=0
      call aldyalc(m,nbe,tag,'ECR_msh2 tag')  ! tag des elements
        if(tag.eq.0)goto 999
      call aldyalc(m,nbs,tagp,'ECR_msh2 tag')  ! tag des points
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
          if(typ(i).eq.triangle)then
            nbfac=nbfac+1
            do j=1,3
              m(tagp+som(j,i)-1)=1 ! point sur peau
            enddo
          elseif(typ(i).eq.tetraedre)then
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
        endif
      enddo
      print*,' nbfac=',nbfac
      nbs_init=0
      do i=1,nbs
        if(m(tagp+i-1) .ne. 0)then
          nbs_init=nbs_init+1
          m(tagp+i-1)=nbs_init   ! pour renumerotation des sommets des faces
        endif
      enddo
      print*,'nbs_init=',nbs_init
      write(nfic1,*)nbs_init   ! nombre de points frontiere xxx.points
      do i=1,nbs
        if(m(tagp+i-1) .ne. 0)then
          write(nfic1,*)(coord(k,i),k=1,3),refs(i)
        endif
      enddo
      close(nfic1)
         
      write(nfic2,*)nbfac      ! nombre de faces            xxx.faces
      do i=1,nbe
        if(m(tag+i-1) .lt. 2)then  ! si on n'a pas encore considerer la face
          m(tag+i-1) = 2
          if(typ(i).eq.triangle)then
            call dc_reff(reff(1,i),refff)
            do j=1,3
              if(getbit(flg(i),j) .eq. non)then ! ref negative:arete non vue
                refff(j)=-1
              endif
            enddo
c           sommets de la face
            write(nfic2,*) 3, (m(tagp+som(j,i)-1),j=1,3)
     +           ,refe(i), (refff(j),j=1,3)     ! refs des 3 aretes
          elseif(typ(i).eq.tetraedre)then
            do k=1,4
              if(vois(k,i).eq.0)then    ! face frontiere
                call dc_reff(reff(1,i),refff)
                write(nfic2,*)3,(m(tagp+som(nusf(j,k),i)-1),j=1,3)    ! sommets de la face
     +             ,refff(6+k), (refff(nua(j,k)),j=1,3)     ! refs des 3 aretes
              elseif(refe(abs(vois(k,i))) .ne. refe(i))then   ! face frontiere
                call dc_reff(reff(1,i),refff)
                write(nfic2,*)3,(m(tagp+som(nusf(j,k),i)-1),j=1,3)     ! sommets de la face
     +             ,refff(6+k), (refff(nua(j,k)),j=1,3)     ! refs des 3 aretes
              endif
            enddo
          endif
        endif
      enddo
      close(nfic2)

      call aldydl(m,tag)
      call aldydl(m,tagp)

      return

999   continue
      print*,'ECR_msh2 :ERREUR ALLOCATION'                              #FR
c     print*,'ECR_msh2 :ERROR WHILE ALLOCATE'                           #GB
      if(tag.gt.0)call aldydl(m,tag)
      if(tagp.gt.0)call aldydl(m,tagp)
      close(nfic1)
      close(nfic2)
      end
