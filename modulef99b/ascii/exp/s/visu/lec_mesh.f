      subroutine lec_mesh(nfic,dimm,nbs,nbe
     + ,typ,som,voi,flg,orig,nume,refe,reff
     + ,coord,refs,num,status)
      integer nfic,dimm,nbs,nbe,na,nf,ns
      integer typ(nbe),som(4,nbe),voi(4,nbe),flg(nbe)
     +      ,orig(nbe),nume(nbe),refe(nbe)
     +      ,reff(2,nbe),refs(nbs),num(nbs)
      integer status
      real coord(dimm,nbs)
      include 'td2d.ins'
      include 'bds.ins'
      external longg
      integer  longg
c=====================================================================
      integer indx,nbss,nbee,nbtg,nuar,nus,vect,deb_edges
c      integer nua
      integer ff(12)
      integer i,j,k,l,kk,n
      character*256 buf
c      real v1(3),v2(3),p1(3),p2(3)
      double precision  coor8(3)
      integer nb_echanti
      parameter(nb_echanti=16)
      integer nusa(2,3) ! numero des 2 sommets de l'arete
      integer next2(2)
      data nusa/1,2 ,2,3 ,3,1/
      data next2 /2,1/

c     NON TRAITES:  ORIG

      status=0
      indx=0
      nbtg=0
      deb_edges=0
1     continue
      read(nfic,'(a)',err=10,end=10)buf
      kk=longg(buf)
      print*,' LEC_MESH buf="',buf(1:kk),'"'
      if(buf.eq.'Dimension')then
        read(nfic,*,err=995,end=994)dimm
      elseif(buf.eq.'Vertices')then
        read(nfic,*,err=995,end=994)nbss
        do j=1,nbss
          read(nfic,*,err=995,end=994)(coor8(k),k=1,dimm),refs(j)
          do k=1,dimm
            if(abs(coor8(k)) .le. 1.d-30)then
              coor8(k)=0.d0
            endif
            coord(k,j)=coor8(k)
          enddo
          num(j)=j    ! numero original du point
        enddo
      elseif(buf.eq.'Edges')then
        read(nfic,*,err=995,end=994)nbee
        deb_edges=indx
        do j=1,nbee
          indx=indx+1
          typ(indx)=segment
          reff(1,indx)=0
          reff(2,indx)=0
          orig(indx)=indx
          read(nfic,*,err=995,end=994)(som(k,indx),k=1,2),refe(indx)
          som(3,indx)=som(1,indx)
          som(4,indx)=0
          flg(indx)=0
c          call cd_reff(reff(1,indx),reff(1,indx))
          call setbit(1,flg(indx),oui)
          call setbit(2,flg(indx),oui)
          call setbit(3,flg(indx),non)
          nume(indx)=j   ! numero original de l'element 
        enddo
      elseif(buf.eq.'RequiredEdges')then
        read(nfic,*,err=995,end=994) n
        do j=1,n
          read(nfic,*,err=995,end=994) k
        enddo
      elseif(buf.eq.'Ridges')then
        read(nfic,*,err=995,end=994) n
        do j=1,n
          read(nfic,*,err=995,end=994) k
        enddo
      elseif(buf.eq.'RequiredVertices')then
        read(nfic,*,err=995,end=994) n
        do j=1,n
          read(nfic,*,err=995,end=994) k
        enddo
      elseif(buf.eq.'Corners')then
        read(nfic,*,err=995,end=994) n
        do j=1,n
          read(nfic,*,err=995,end=994) k
        enddo
      elseif(buf.eq.'Tangents')then
        read(nfic,*,err=995,end=994) n
        do j=1,n
          read(nfic,*,err=995,end=994) (coor8(k),k=1,dimm)
        enddo
      elseif(buf.eq.'Normals')then
        read(nfic,*,err=995,end=994) n
        do j=1,n
          read(nfic,*,err=995,end=994) (coor8(k),k=1,dimm)
        enddo
      elseif(buf.eq.'NormalAtVertices')then
        read(nfic,*,err=995,end=994) n
        do j=1,n
          read(nfic,*,err=995,end=994) i,k
        enddo
      elseif(buf.eq.'NormalAtTriangleVertices')then
        read(nfic,*,err=995,end=994) n
        do j=1,n
          read(nfic,*,err=995,end=994) i,l,k
        enddo
      elseif(buf.eq.'NormalAtQuadrilateralVertices')then
        read(nfic,*,err=995,end=994) n
        do j=1,n
          read(nfic,*,err=995,end=994) i,l,k
        enddo
      elseif(buf.eq.'Triangles')then
        read(nfic,*,err=995,end=994)nbee
        do j=1,nbee
          indx=indx+1
          typ(indx)=triangle
          reff(1,indx)=0
          reff(2,indx)=0
          som(4,indx)=0
          orig(indx)=indx
          read(nfic,*,err=995,end=994)(som(k,indx),k=1,3),refe(indx)
          flg(indx)=0
          call setbit(1,flg(indx),oui)
          call setbit(2,flg(indx),oui)
          call setbit(3,flg(indx),oui)
          nume(indx)=j   ! numero original de l'element 
        enddo
      elseif(buf.eq.'Quadrangles' .or. buf.eq.'Quadrilaterals')then
        read(nfic,*,err=995,end=994)nbee
        do j=1,nbee
          indx=indx+1
          read(nfic,*,err=995,end=994)(ff(k),k=1,4),refe(indx)
          typ(indx)=triangle
          reff(1,indx)=0
          reff(2,indx)=0
          orig(indx)=indx
          som(1,indx)=ff(3)
          som(2,indx)=ff(1)
          som(3,indx)=ff(2)
          som(4,indx)=0
          flg(indx)=0
          call setbit(1,flg(indx),non)
          call setbit(2,flg(indx),oui)
          call setbit(3,flg(indx),oui)
          nume(indx)=j   ! numero original de l'element 
          indx=indx+1
          typ(indx)=triangle
          refe(indx)=refe(indx-1)
          reff(1,indx)=0
          reff(2,indx)=0
          orig(indx)=indx-1
          som(1,indx)=ff(1)
          som(2,indx)=ff(3)
          som(3,indx)=ff(4)
          som(4,indx)=0
          flg(indx)=0
          call setbit(1,flg(indx),non)
          call setbit(2,flg(indx),oui)
          call setbit(3,flg(indx),oui)
          nume(indx)=j   ! numero original de l'element 
        enddo
      elseif(buf.eq.'Tetrahedra')then
        read(nfic,*,err=995,end=994)nbee
        do j=1,nbee
          indx=indx+1
          typ(indx)=tetraedre
          reff(1,indx)=0
          reff(2,indx)=0
          orig(indx)=indx
          read(nfic,*,err=995,end=994)(som(k,indx),k=1,4),refe(indx)
          flg(indx)=0
          call setbit(1,flg(indx),oui)
          call setbit(2,flg(indx),oui)
          call setbit(3,flg(indx),oui)
          call setbit(4,flg(indx),oui)
          nume(indx)=j   ! numero original de l'element 
        enddo
      elseif(buf.eq.'EdgesTangent')then
        read(nfic,*,err=995,end=994) n
        do j=1,n
          read(nfic,*,err=995,end=994) i,l,k
        enddo
      elseif(buf.eq.'EdgesTangent'.or.buf.eq.'EdgesTangence')then
c        read(nfic,*,err=995,end=994)nbtg
c        if(nbtg.gt.0)then
c          call aldyalc(m,nbtg,nuar,'lire mesh aretes tg')
c          call aldyalc(m,nbtg,nus,'lire mesh sommet tg')
c          call aldyalc(m,dimm*nbtg,vect,'lire mesh vecteur tg')
c          do j=1,nbtg
c            read(nfic,*,err=995,end=994) m(nuar+j-1),m(nus+j-1)
c     +          ,(xm(vect+dimm*(j-1)+k-1),k=1,dimm)
c          enddo
c        endif
      elseif(buf.eq.'GeometricalSupportOfVertices')then
        do j=1,nbss
          read(nfic,*,err=995,end=994) i,l,(coor8(k),k=1,dimm)
        enddo
      elseif(buf.eq.'SupportOfVertices')then
        do j=1,nbss
          read(nfic,*,err=995,end=994) i,l,(coor8(k),k=1,dimm)
        enddo
      elseif(buf.eq.'SupportOfQuadrangles')then
      elseif(buf.eq.'GeometricalSupportOfQuadrangles')then
      elseif(buf.eq.'SupportOfTriangles')then
      elseif(buf.eq.'GeometricalSupportOfTriangles')then
      elseif(buf.eq.'CrackedEdges')then
      elseif(buf.eq.'CrackedTriangles')then
      elseif(buf.eq.'CrackedQuadrangles')then
      elseif(buf.eq.'EquivalencedEdges')then
      elseif(buf.eq.'EquivalencedTriangles')then
      elseif(buf.eq.'EquivalencedQuadrangles')then
      elseif(buf.eq.'PhysicsReference')then
      elseif(buf.eq.'Geometry')then
      elseif(buf.eq.'Pentahedra')then
      elseif(buf.eq.'Hexahedra')then
      elseif(buf.eq.'SubDomain')then
      elseif(buf.eq.'BoundingBox')then
      elseif(buf.eq.'End')then
        goto 10
      endif
      goto 1
10    continue    ! fin lecture correcte
      if(nbtg.gt.0)then
c        do j=1,nbtg
c          nua=m(nuar+j-1) + deb_edges  ! numero du segment
c          do k=1,dimm
c            p1(k)=coord(k,som(m(nus+j-1),nua))
c            v1(k)=xm(vect+dimm*(j-1)+k-1)
c          enddo
c          do k=j+1,nbtg
c            if(   m(nuar+k-1).eq. m(nuar+j-1)
c     +      .and. m(nus+k-1) .ne. m(nus+j-1))then ! si on retrouve l'arete
c              do kk=1,dimm
c                p2(kk)=coord(kk,som(m(nus+k-1),nua))
c                v2(kk)=xm(vect+dimm*(k-1)+kk-1)
c              enddo
c              call gen_cubic(p1,p2,v1,v2,nb_echanti,coord(1,nbss+1)
c     +                ,dimm)
c              indx=indx+1
c              typ(indx)=segment
c              refe(indx)=refe(nua)
c              som(1,indx)=som(1,nua)
c              som(2,indx)=nbss+1
c              som(3,indx)=som(1,indx)
c              som(4,indx)=0
c              reff(1,indx)=0
c              reff(2,indx)=0
c              flg(indx)=0
c              call setbit(1,flg(indx),oui)
c              call setbit(2,flg(indx),oui)
c              call setbit(3,flg(indx),non)
c              nume(indx)=j   ! numero original de l'element 
c              do i=1,nb_echanti
c                indx=indx+1
c                typ(indx)=segment
c                refe(indx)=refe(nua)
c                som(1,indx)=nbss+i
c                refs(nbss+i)=0
c                if(i.ne.nb_echanti)then
c                  som(2,indx)=nbss+i+1
c                else
c                  som(2,indx)=som(2,nua)
c                  som(2,nua)=nbss+1
c                endif
c                som(3,indx)=som(1,indx)
c                som(4,indx)=0
c                reff(1,indx)=0
c                reff(2,indx)=0
c                flg(indx)=0
c                call setbit(1,flg(indx),oui)
c                call setbit(2,flg(indx),oui)
c                call setbit(3,flg(indx),non)
c                nume(indx)=j   ! numero original de l'element 
c              enddo
c              nbss=nbss+nb_echanti
c              goto 11
c            endif
c          enddo
c11        continue
c        enddo
        call aldydl(m,nuar)
        call aldydl(m,nus)
        call aldydl(m,vect)
      endif
      nbs=nbss
      nbe=indx
      close(nfic)
      return

994   continue
      print*,' dernier enregistrement lu:',j
      print*,' buffer="',buf(1:kk),'"'
      buf='               END OF FILE dans lecture msh '                #FR
c     buf='               END OF FILE while reading '                   #GB
      goto 10000
995   continue
      print*,' dernier enregistrement lu:',j
      print*,' buffer="',buf(1:kk),'"'
      buf='               ERREUR dans lecture msh '                     #FR
c     buf='               ERREUR while reading '                        #GB
      goto 10000

10000 continue
      if(nbtg.gt.0)call aldydl(m,nuar)
      if(nbtg.gt.0)call aldydl(m,nus)
      if(nbtg.gt.0)call aldydl(m,vect)
      close(nfic)
      call instxt(outfil,'LEC_MESH A DETECTE UNE ERREUR:')              #FR
c     call instxt(outfil,'LEC_MESH A DETECTED A ERROR:')                #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      call dring
      status=1
      print*,buf
      end
!========================================================================
      subroutine gen_cubic(p1,p2,v1,v2,n,coor,dimm)
      real       p1(3),v1(3),p2(3),v2(3)
      integer n,dimm
      real coor(dimm,n)  ! n echantillons extremitees pas  comprises

      double precision  t,a(3),b(3)
      integer j,k

      if(n.le.0)return
      do k=1,dimm
        a(k)=  2.d0*P1(k) - 2.d0*P2(k) +      V1(k) + V2(k)
        b(k)= -3.d0*P1(k) + 3.d0*P2(k) - 2.d0*V1(k) - V2(k)
      enddo
      do j=1,n    ! ne genere pas les extremitees
        t=dble(j)/dble(n+1)
        do k=1,dimm
          coor(k,j)= t*(t*(t*a(k)+b(k))+v1(k))+p1(k)
        enddo
      enddo
      end
