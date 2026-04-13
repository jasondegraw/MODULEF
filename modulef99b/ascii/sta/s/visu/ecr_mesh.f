      subroutine ecr_mesh(typob,dimob,nbs,nbe,coor,som,typ,vois
     +       ,refe,refs,reff,name_out,skin,m)
      character*4 typob
      integer dimob,nbs,nbe,ns
      real coor(dimob,nbs)
      integer som(4,nbe),vois(4,nbe),typ(nbe),refe(nbe),reff(2,nbe)
      integer refs(nbs)
      character*(*) name_out
      logical skin
      integer m(*)

      include 'ppyg_typ.ins'
      integer i,j,k,l_out,nfic,nbfac,nbedge,nbtet,refff(10),tag,nbs_init
      integer tagp,status
      logical ok
      character*255 nomout
      integer nusf(3,4) ! numero des 3 sommets d'une face d'un tetra 
      integer nust(2,3) ! numero des 2 sommets d'une arete d'un triangle
      integer nua(3,4)  ! numero des 3 aretes d'une face d'un tetra
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data nua/ 4,5,6, 6,3,2, 1,3,5, 4,2,1/
      data nust/1,2, 2,3, 3,1 /

      l_out = len(name_out)
      nomout=name_out(1:l_out)

      print*,'ECR_mesh "',dimob,',',typob,'" skin',skin
     +      ,' SUR    "',nomout(1:l_out),'.points"'

      call trunit(nfic)     
      call ouvrir(nfic,nomout(1:l_out)//'.mesh'                       
     +        ,'FORMATTED',0,status)
      if(status.ne.0)then
        print*,'ECR_mesh  ERREUR SUR OPEN de "'                         #FR
c       print*,'ECR_mesh  ERROR WHILE OPENNING  "'                      #GB
     +                    ,nomout(1:l_out)//'.mesh','"'
        return
      endif
      write(nfic,*) 'MeshVersionFormatted ',' 0 '
      write(nfic,*)'#     Geometrie cree par VISU a partir de "'
     +                ,nomout(1:l_out),'"'
      write(nfic,*) 'Dimension'
      write(nfic,*)    dimob

      if(skin)then
c       comptage des faces et aretes frontieres
        tag=0
        tagp=0
        call aldyalc(m,nbe,tag,'ECR_mesh tag')  ! tag des elements
          if(tag.eq.0)goto 999
        call aldyalc(m,nbs,tagp,'ECR_mesh tag')  ! tag des points
          if(tagp.eq.0)goto 999
        do i=1,nbe
          m(tag+i-1)=0
        enddo
        do i=1,nbs
          m(tagp+i-1)=0
        enddo
        nbfac=0
        nbedge=0
        nbtet=0
        do i=1,nbe
          if(typ(i).eq.segment)then
            ns=1
          elseif(typ(i).eq.triangle)then
            ns=3
            if(dimob.eq.3) ns=1
          elseif(typ(i).eq.tetraedre)then
            ns=4
          else
            ns=0
          endif
          if(m(tag+i-1) .lt. 1)then
            m(tag+i-1)=1
            do k=1,ns 
              ok= vois(k,i).eq.0 .or. typ(i).eq.segment ! si pas de voisin
     +            .or. typ(i).eq.triangle.and.dimob.eq.3
              if( .not. ok )then
                 ok= refe(abs(vois(k,i))) .ne. refe(i)    ! si pas meme ref / voisin
     +              .and. m(tag+abs(vois(k,i))-1) .lt. 1  ! et voisin pas flage
              endif
              if(ok)then
                if(typ(i).eq.tetraedre)then 
                  nbfac=nbfac+1
                  do j=1,3
                    m(tagp+som(nusf(j,k),i)-1)=1 ! sommets de la face k
                  enddo
                elseif(typ(i).eq.triangle)then
                  if(dimob.eq.3)then ! on garde le triangle en entier
                    nbfac=nbfac+1
                    do j=1,3
                      m(tagp+som(j,i)-1)=1 ! sommets du triangle i
                    enddo
                  else
                    ndedge=nbedge+1
                    do j=1,2 
                      m(tagp+som(nust(j,k),i)-1)=1 ! sommets de l'arete k
                    enddo
                  endif
                elseif(typ(i).eq.segment)then
                  ndedge=nbedge+1
                  do j=1,2 
                    m(tagp+som(j,i)-1)=1 ! extremitees du segment i
                  enddo
                endif
              endif
            enddo
          endif
        enddo
 
        nbs_init=0
        do i=1,nbs
          if(m(tagp+i-1) .ne. 0)then
            nbs_init=nbs_init+1
            m(tagp+i-1)=nbs_init   ! pour renumerotation des sommets des faces
          endif
        enddo
 
        print*,' nbfac=',nbfac,' nbedge=',nbedge,' nbs_init=',nbs_init
  
        write(nfic,*)'#  ensemble des points  SKIN (x y refs)'
        write(nfic,*) 'Vertices'
        write(nfic,*) nbs_init   ! nombre de points frontiere xxx.mesh
        do i=1,nbs
          if(m(tagp+i-1) .ne. 0)then
            write(nfic,*)(coor(k,i),k=1,dimob),refs(i)
          endif
        enddo
          
        if(nbfac.gt.0)then
          write(nfic,*)'#  ensemble des triangles  (p1 p2 p3 ref)'
          write(nfic,*) 'Triangles'
          write(nfic,*) nbfac      ! nombre de faces 
          do i=1,nbe
            if(typ(i).eq.segment)then ! on les saute
              ns=0
            elseif(typ(i).eq.triangle)then ! on les saute
              ns=0
              if(dimob.eq.3) ns=1
            elseif(typ(i).eq.tetraedre)then
              ns=4
            else
              ns=0
            endif
            if(m(tag+i-1) .lt. 2)then  ! si on n'a pas encore considerer la face
              m(tag+i-1) = 2
              do k=1,ns
                ok= vois(k,i) .eq. 0  .or. typ(i).eq.segment ! si pas de voisin
     +            .or. typ(i).eq.triangle.and.dimob.eq.3
                if( .not. ok )then
                   ok= refe(abs(vois(k,i))) .ne. refe(i)    ! si pas meme ref / voisin
     +                .and. m(tag+abs(vois(k,i))-1) .lt. 2  ! et voisin pas flage
                endif
                if(ok)then
                  call dc_reff(reff(1,i),refff)
                  if(typ(i).eq.tetraedre)then 
                    write(nfic,*)(m(tagp+som(nusf(j,k),i)-1),j=1,3)    ! sommets de la face k
     +               ,refff(6+k)
                  elseif(typ(i).eq.triangle)then 
                    if(dimob.eq.3)then ! on garde le triangle en entier
c                     sommets du triangle k + refe
                      write(nfic,*)(m(tagp+som(j,i)-1),j=1,3),refff(6+k)
                    else
c                     sommets de l'arete k + refe
                      write(nfic,*)(m(tagp+som(nust(j,k),i)-1),j=1,2)
     +               ,refff(6+k)
                    endif
                  elseif(typ(i).eq.segment)then
                    write(nfic,*)(m(tagp+som(j,i)-1),j=1,2)    ! extremitees du segment
     +               ,refff(6+k)
                  endif
                endif
              enddo
            endif
          enddo
        endif
        if(nbedge.gt.0)then 
          write(nfic,*)'#  ensemble des aretes  (p1 p2 ref)'
          write(nfic,*) 'Edges'
          write(nfic,*) nbedge      ! nombre d'arete
          do i=1,nbe
            if(typ(i).eq.segment)then
              ns=1
            elseif(typ(i).eq.triangle)then
              ns=3
              if(dimob.eq.3) ns=0
            elseif(typ(i).eq.tetraedre)then ! on les saute
              ns=0
            else
              ns=0
            endif
            if(m(tag+i-1) .lt. 3)then  ! si on n'a pas encore considerer la face
              m(tag+i-1) = 3
              do k=1,ns
                ok= vois(k,i) .eq. 0  .or. typ(i).eq.segment ! si pas de voisin
                if( .not. ok )then
                   ok= refe(abs(vois(k,i))) .ne. refe(i)    ! si pas meme ref / voisin
     +                .and. m(tag+abs(vois(k,i))-1) .lt. 3  ! et voisin pas flage
                endif
                if(ok)then
                  call dc_reff(reff(1,i),refff)
                  if(typ(i).eq.tetraedre)then 
                    write(nfic,*)(m(tagp+som(nusf(j,k),i)-1),j=1,3)    ! sommets de la face k
     +               ,refff(6+k)
                  elseif(typ(i).eq.triangle)then 
                    write(nfic,*)(m(tagp+som(nust(j,k),i)-1),j=1,2)    ! sommets de l'arete k
     +               ,refff(6+k)
                  elseif(typ(i).eq.segment)then
                    write(nfic,*)(m(tagp+som(j,i)-1),j=1,2)    ! extremitees du segment
     +               ,refff(6+k)
                  endif
                endif
              enddo
            endif
          enddo
        endif
        call aldydl(m,tag)
        call aldydl(m,tagp)
      else  ! si pas skin
        write(nfic,*)'#  ensemble des points PAS SKIN (x y z refs)'
        write(nfic,*) 'Vertices'
        write(nfic,*) nbs
        do i=1,nbs
          write(nfic,*)(coor(k,i),k=1,dimob),refs(i)
        enddo
        nbfac=0
        nbedge=0
        nbtet=0
        do i=1,nbe
          if(typ(i).eq.triangle)then   ! triangles
            nbfac=nbfac+1
          elseif(typ(i).eq.segment)then  ! segments
            nbedge=nbedge+1
          elseif(typ(i).eq.tetraedre)then
            nbtet=nbtet+1
          endif
        enddo
        if(nbfac.gt.0)then
          write(nfic,*) 'Triangles'
          write(nfic,*)nbfac
          do i=1,nbe
            if(typ(i).eq.triangle)then   ! triangles
              call dc_reff(reff(1,i),refff)
              write(nfic,*)(som(j,i),j=1,3), refff(1)
            endif
          enddo
        endif
        if(nbedge.gt.0)then
          write(nfic,*) 'Edges'
          write(nfic,*) nbedge
          do i=1,nbe
            if(typ(i).eq.segment)then  ! segments
              call dc_reff(reff(1,i),refff)
              write(nfic,*)(som(j,i),j=1,2), refff(1)
            endif
          enddo
        endif
        if(nbtet.gt.0)then
          write(nfic,*) 'Tetrahedra'
          write(nfic,*) nbtet
          do i=1,nbe
            if(typ(i).eq.tetraedre)then
              call dc_reff(reff(1,i),refff)
              write(nfic,*) (som(j,i),j=1,4),refff(1)
            endif
          enddo
        endif
      endif
      write(nfic,*) 'End'
      close(nfic)
      return

999   continue
      print*,'ECR_mesh :ERREUR ALLOCATION'                              #FR
c     print*,'ECR_mesh :ERROR WHILE ALLOCATE'                           #GB
      if(tag.gt.0)call aldydl(m,tag)
      if(tagp.gt.0)call aldydl(m,tagp)
      close(nfic)
      end
