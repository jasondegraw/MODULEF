      subroutine ecr_nopo(typob,dimob,nbs,nbe,coor,som,typ,vois
     +       ,refe,refs,reff,name_out,skin,m,xm)
      character*4 typob
      integer dimob,nbs,nbe
      real coor(dimob,nbs)
      integer som(4,nbe),vois(4,nbe),typ(nbe),refe(nbe),reff(2,nbe)
      integer refs(nbs)
      character*(*) name_out
      logical skin
      integer m(*)
      real   xm(*)

      include 'ppyg_typ.ins'
      integer i,j,k,l,l_out,nfic1,lmax,tag,tagp,refff(10),nbs_init,nbfac
      integer skin_elm,skin_refe,skin_refa,skin_coor,skin_refs
      integer mem
      real xmem
      equivalence(mem,xmem)
      integer status
      character*255 nomout
      integer nusf(3,4)  ! numero des 3 sommets d'une face 
      integer nua(3,4)   ! numero des 3 aretes d'une face 
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data nua/ 4,5,6, 6,3,2, 1,3,5, 4,2,1/
      
      l_out = len(name_out)
      nomout=name_out(1:l_out)

      print*,'ECR_nopo "',dimob,',',typob,'" skin',skin
     +      ,' SUR    "',nomout(1:l_out),'.nopo"'
      if(dimob.eq.2  .and. skin)then
        print*,'Ecriture impossible de "',nomout(1:l_out)               #FR
     +      ,'.nopo"   car dimobj=',dimob,' et skin=',skin              #FR
c       print*,'Impossible write of "',nomout(1:l_out)                  #GB
c    +      ,'.nopo"   because dimobj=',dimob,' and skin=',skin         #GB
        print*,'  refuse only if: dimob=2 & skin '
        return
      endif 

      call trunit(nfic1)
      call ouvrir(nfic1,nomout(1:l_out)//'.nopo'                       
     +        ,'UNFORMATTED',0,status)
      if(status.ne.0)then
        print*,'ECR_nopo  ERREUR SUR OPEN de "'                         #FR
c       print*,'ECR_nopo  ERROR WHILE OPENNING  "'                      #GB
     +                    ,nomout(1:l_out)//'.nopo','"'
        return
      endif

      tag=0
      tagp=0
      if(skin)then ! extraction de la peau
c       comptage des faces frontieres
        call aldyalc(m,nbe,tag,'ECR_nopo skin tag')  ! tag des elements
          if(tag.eq.0)goto 999
        call aldyalc(m,nbs,tagp,'ECR_nopo skin tagp')  ! tag des points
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
        do i=1,nbs
          if(m(tagp+i-1) .ne. 0)then
            nbs_init=nbs_init+1
            m(tagp+i-1)=nbs_init   ! pour renumerotation des sommets des faces
          endif
        enddo
  
        call aldyalc(m,dimob*nbs_init, skin_coor, ' ecr_nopo skin_coor')
        call aldyalc(m,nbs_init,   skin_refs, 'ecr_nopo skin_refs')
        j=0
        do i=1,nbs
          if(m(tagp+i-1) .ne. 0)then
            j=j+1   ! un point de plus
            do k=1,dimob
              xm(skin_coor+dimob*(j-1)+k-1)=coor(k,i)
            enddo
            m(skin_refs+j-1)=refs(i)
          endif
        enddo
           
        call aldyalc(m,3*nbfac, skin_elm ,'ecr_nopo skin_elm')
        call aldyalc(m,nbfac  , skin_refe,'ecr_nopo skin_refe')
        call aldyalc(m,3*nbfac, skin_refa,'ecr_nopo skin_refa')
           
        l=0
        do i=1,nbe
          if(m(tag+i-1) .lt. 2)then  ! si on n'a pas encore considerer la face
            m(tag+i-1) = 2
            do k=1,4
              if(vois(k,i).eq.0)then    ! face frontiere
                call dc_reff(reff(1,i),refff)
                 l=l+1    ! une face de plus
                 do j=1,3
                   m(skin_elm+3*(l-1)+j-1)=m(tagp+som(nusf(j,k),i)-1)  ! sommets de la face
                   m(skin_refa+3*(l-1)+j-1)=refff(nua(j,k))            ! refs des 3 aretes
                 enddo
                 m(skin_refe+l-1)=refff(6+k)                           ! ref de la face
              elseif(refe(abs(vois(k,i))) .ne. refe(i))then   ! face frontiere
                call dc_reff(reff(1,i),refff)
                 l=l+1    ! une face de plus
                 do j=1,3
                   m(skin_elm+3*(l-1)+j-1)=m(tagp+som(nusf(j,k),i)-1)  ! sommets de la face
                   m(skin_refa+3*(l-1)+j-1)=refff(nua(j,k))            ! refs des 3 aretes
                 enddo
                 m(skin_refe+l-1)=refff(6+k)                           ! ref de la face
              endif
            enddo
          endif
        enddo
        call aldydl(m,tag)
        call aldydl(m,tagp)
        call aldymx(m,lmax)
        call aldyalc(m,lmax-100,MEM,'ECR_NOPO mem pour nopo skin mdf')
        call ecr_nopo2(dimob, nbs_init, nbfac,xm(skin_coor), m(skin_elm)
     +              ,m(skin_refe), m(skin_refs), m(skin_refa), name_out
     +              ,m(mem), xm(mem), lmax-100, nfic1)
      
        call aldydl(m,mem)
        call aldydl(m,skin_coor)
        call aldydl(m,skin_refs)
        call aldydl(m,skin_elm)
        call aldydl(m,skin_refe)
        call aldydl(m,skin_refa)
        return
      elseif(dimob.eq.2)then
        call aldyalc(m,3*nbe,skin_refa,'ecr_nopo refa 2d')
        l=0
        do i=1,nbe
          l=l+1
          call dc_reff(reff(1,i),refff)
          do j=1,3
            m(skin_refa+3*(l-1)+j-1)=refff(j)            ! refs des 3 aretes
          enddo
        enddo
        call aldymx(m,lmax)
        call aldyalc(m,lmax-100,MEM,'ECR_NOPO memoire pour nopo 2 mdf')
        call ecr_nopo2(dimob, nbs, nbe, coor, som
     +                ,refe, refs, m(skin_refa), name_out
     +                ,m(mem), xm(mem), lmax-100, nfic1)
      
        call aldydl(m,mem)
        call aldydl(m,skin_refa)
      elseif(dimob.eq.3)then
        call aldymx(m,lmax)
        call aldyalc(m,lmax-100,MEM,'ECR_NOPO memoire pour nopo 3 mdf')
        call ecr_nopo3(dimob, nbs, nbe, coor, som
     +                ,refe, refs, reff, name_out
     +                ,m(mem), xm(mem), lmax-100, nfic1)
      
        call aldydl(m,mem)
      endif
      close(nfic1)
      return

999   continue
      print*,'ECR_nopo :ERREUR ALLOCATION'                              #FR
c     print*,'ECR_nopo :ERROR WHILE ALLOCATE'                           #GB
      if(tag.gt.0)call aldydl(m,tag)
      if(tagp.gt.0)call aldydl(m,tagp)
      close(nfic1)
      end
c===============================================================
      subroutine ecr_nopo2(dimob,nbs,nbe,coor,som
     +       ,refe,refs,refa,name_out,m,xm,lmax,nfic1)
      integer dimob,nbs,nbe,lmax,nfic1
      real coor(dimob,nbs)
      integer som(3,nbe),refe(nbe),refa(3,nbe)
      integer refs(nbs)
      character*(*) name_out
      integer m(*)
      real   xm(*)
            
      integer j,ia1,iret
      integer iadesc,ianofs,ianofa,ianoff,iacoor,ninopo

      call initis(M,lmax,0,0)
      call tuer('DESC',m)
      call tuer('NOFS',m)
      call tuer('NOFA',m)
      call tuer('NOFF',m)
      call tuer('COOR',m)

      CALL READRE(1,'DESC',IADESC,5*NBE,M,IRET)
      CALL READRE(1,'NOFS',IANOFS,3*NBE,M,IRET)
      CALL READRE(1,'NOFA',IANOFA,3*NBE,M,IRET)
      CALL READRE(1,'NOFF',IANOFF,3*NBE,M,IRET)
      CALL READRE(2,'COOR',IACOOR,dimob*NBS,M,IRET)

      do  j=1,nbe
         ia1 = iadesc + 5 * ( j - 1 )
         m(ia1    )  = 3   ! triangles
         m(ia1 + 1 ) = refe(j)   ! dous dom
         m(ia1 + 2 ) = som(1,j)
         m(ia1 + 3 ) = som(2,j)
         m(ia1 + 4 ) = som(3,j)
      enddo
      do  j=1,3*nbe
         m( ianofa + j - 1 ) = 0
         m( ianofs + j - 1 ) = 0
         m( ianoff + j - 1 ) = 0
      enddo
      do  j=1,nbs
         xm( iacoor + dimob * ( j - 1 )     ) = coor(1,j)
         xm( iacoor + dimob * ( j - 1 ) + 1 ) = coor(2,j)
         if(dimob.eq.3)then
           xm( iacoor + dimob * ( j - 1 ) + 2 ) = coor(3,j)
         endif
      enddo

      call ref2nopo(m(ianofs),m(ianofa),nbs,nbe,som,refs,refa)

      ninopo = 0
      call conopo(m,xm,dimob,nbe,nbs,iadesc,ianofs,ianofa,ianoff
     +         ,iacoor,nfic1,ninopo)
      CALL IMNOPO(M,nfic1,NINOPO,1)  
      end
c===============================================================
      subroutine ref2nopo(nofs,nofa,ns,ne,elm,refp,refa)
c     cree des ref pour nopo
      integer ns,ne,nofs(3,ne),nofa(3,ne)
      integer elm(3,ne),refp(ns),refa(3,ne)
c-----------------------------------------------------------------------
      integer i,k,f
      integer aa(3)      ! corespondance arete msh3 arete mdf
      data aa/2,3,1/ 
      
      print*,'REF2NOPO'
      do i=1,ne   ! pour chaque triangle
        do k=1,3
          nofs(k,i)=refp(elm(k,i))
        enddo
        do f=1,3 ! pour chaque arete
          nofa(aa(f),i)=refa(f,i)       ! ref de la face 
        enddo
      enddo
      end
c===============================================================
      subroutine ecr_nopo3(dimob,nbs,nbe,coor,som
     +       ,refe,refs,reff,name_out,m,xm,lmax,nfic1)
      integer dimob,nbs,nbe,lmax,nfic1
      real coor(dimob,nbs)
      integer som(4,nbe),refe(nbe),reff(2,nbe)
      integer refs(nbs)
      character*(*) name_out
      integer m(*)
      real   xm(*)
            
      integer j,ia1,iret
      integer iadesc,ianofs,ianofa,ianoff,iacoor,ninopo

      call initis(M,lmax,0,0)
      call tuer('DESC',m)
      call tuer('NOFS',m)
      call tuer('NOFA',m)
      call tuer('NOFF',m)
      call tuer('COOR',m)

      CALL READRE(1,'DESC',IADESC,6*NBE,M,IRET)
      CALL READRE(1,'NOFS',IANOFS,4*NBE,M,IRET)
      CALL READRE(1,'NOFA',IANOFA,6*NBE,M,IRET)
      CALL READRE(1,'NOFF',IANOFF,4*NBE,M,IRET)
      CALL READRE(2,'COOR',IACOOR,3*NBS,M,IRET)

      do  j=1,nbe
         ia1 = iadesc + 6 * ( j - 1 )
         m(ia1    )  = 5   ! tetraedre 
         m(ia1 + 1 ) = 1   ! dous dom
         m(ia1 + 2 ) = som(1,j)
         m(ia1 + 3 ) = som(2,j)
         m(ia1 + 4 ) = som(3,j)
         m(ia1 + 5 ) = som(4,j)
      enddo
      do  j=1,4*nbe
         m( ianofs + j - 1 ) = 0
         m( ianoff + j - 1 ) = 0
      enddo
      do  j=1,6*nbe
         m( ianofa + j - 1 ) = 0
      enddo
      do  j=1,nbs
         xm( iacoor + 3 * ( j - 1 )     ) = coor(1,j)
         xm( iacoor + 3 * ( j - 1 ) + 1 ) = coor(2,j)
         xm( iacoor + 3 * ( j - 1 ) + 2 ) = coor(3,j)
      enddo

      call ref3nopo(m(ianofs),m(ianofa),m(ianoff),nbs,nbe
     +              ,som,refs,reff)
      ninopo = 0
      call conopo(m,xm,dimob,nbe,nbs,iadesc,ianofs,ianofa,ianoff
     +         ,iacoor,nfic1,ninopo)
      CALL IMNOPO(M,nfic1,NINOPO,1)  
      end
c===============================================================
      subroutine ref3nopo(nofs,nofa,noff,ns,ne,elm,refp,reff)
c     cree des ref pour nopo
      integer ns,ne,nofs(4,ne),nofa(6,ne),noff(4,ne)
      integer elm(4,ne),refp(ns),reff(2,ne)
c-----------------------------------------------------------------------
      integer i,k,l,f,a,nofaa(6),nofff(4),refff(10)
      integer sf(4)      ! correspondance numero sommet, numero face
      integer as2(2,6)   ! correspondance numero arete,  2 numero sommets 
      integer fs3(3,4)   ! correspondance numero face,  3 numero sommets 
      integer aa(6)      ! corespondance arete msh3 arete mdf
      integer nusf(3,4)  ! numero des 3 sommets d'une face 
      integer nusa(2,6)  ! numero des 2 sommets des aretes
      integer nua(3,4)   ! numero des 3 aretes d'une face 
      data aa/1,3,4,2,5,6/ 
      data sf/4,2,3,1/
      data as2/1,2, 2,3, 3,1, 1,4, 2,4, 3,4/
      data fs3/1,2,3, 1,3,4, 1,2,4, 2,3,4/
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data nusa/1,2, 1,3, 1,4, 2,3, 2,4, 3,4/
      data nua/ 4,5,6, 6,3,2, 1,3,5, 4,2,1/
      
      print*,'REF2NOPO'
      do i=1,ne   ! pour chaque tetraedre 
        do k=1,4 ! pour chaque sommet 
           nofs(k,i)=refp(elm(k,i))     ! on reporte le nuref des sommets 
        enddo
        call dc_reff(reff(1,i),refff)
        do f=1,4 ! pour chaque face 
          nofff(f)=refff(6+f)       ! ref de la face 
        enddo
        do a=1,6 ! pour chaque arete 
          nofaa(a)=refff(a)
        enddo
        do l=1,4 ! on passe en format modulef 
          noff(sf(l),i)=nofff(l)
        enddo
        do l=1,6 ! on passe en format modulef 
          nofa(aa(l),i)=nofaa(l)
        enddo
      enddo
      end
