      subroutine criticaltet( ptf,pto,ptoc,dim
     +      ,coord,som,voi,typ,nbs,nbe
     +      ,solut2,nbcsol,nbsol,coul
     +      ,ptcur,aplcur,anfac,anelm,lmax
     +      ,p,vv,tt,nue,res,cofv,trac,isi)
      integer ptf,pto,ptoc,nbs,nbe,dim,nbcsol,nbsol,coul,lmax
      real coord(dim,nbs),solut2(nbcsol,nbsol)
      integer som(4,nbe),voi(4,nbe),typ(nbe)
      integer ptcur(nbe),aplcur(lmax),anfac(lmax),anelm(lmax)
      real p(3,4),vv(3,4),tt(9,3),cofv
      integer nue,res,trac,isi
c     ptcur pour chaque occurence: tableau des adresses des elements dans anelm
c     aplcur tableau des pointeurs sur des listes de lignes de courants 
c                             et de points caracteristiques
c       definitions des elements de ces listes
c         next bloc
c         typ  si > 0 point caracteristique   c'est son type
c                x0
c                y0
c                z0
c              si < 0  ligne de courant
c                sens
c                flag fleche
c                nb points
c                x,y,z des nb points
c
c     trac= vecteur ou tenseur
c     isi =1 | 2 | 3 selon le vecteur propre choisi pour le tenseur
      include 'td2d.ins'
      include 'bds.ins'
      real volume
      external volume
c ======================================================================
      integer i,k,l,nbsens,nue1,maxnbp
      real p0(3),pt(3),vp1(3),vp2(3),vp3(3),r1,r2,r3
      character*2 ptctyp
      integer nuf
      real pp(3,3)
      parameter(maxnbp=1333)  
      real xyz(3,maxnbp)
      integer nusf(3,4) ! numero des 3 sommets d'une face 
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
       
c      call draw3(0)
      res=1   ! retour pas ok
      call critictet(p(1,1),p(1,2),p(1,3),p(1,4)
     +             ,vv(1,1),vv(1,2),vv(1,3),vv(1,4)
     +  ,dim,outfil,ptctyp,pt,vp1,vp2,vp3,r1,r2,r3,maxnbp)
      if(ptctyp.ne.'00')then
c       verification que ce point n'est pas sur une face frontiere
c        (cas des condition aux limites nulles)
        do nuf=1,4
          if(voi(nuf,nue).eq.0)then  ! la face nuf du tetraedre est frontiere
            do l=1,3
              do k=1,3
c               sommets du triangle
                pp(k,l)=coord(k,som(nusf(l,nuf),nue))
              enddo
            enddo
c            print*,'     vol1=',volume(pp(1,1),pp(1,2),pp(1,3),pt)
c            print*,'     vol=',volume(p(1,1),p(1,2),p(1,3),p(1,4))
c            print*,'     vol1/vol=',volume(pp(1,1),pp(1,2),pp(1,3),pt)
c     +                  /volume(p(1,1),p(1,2),p(1,3),p(1,4))
c            print*,'     r1,r2,r3',r1,r2,r3
            if(volume(pp(1,1),pp(1,2),pp(1,3),pt)
     +      .le.1.e-5*volume(p(1,1),p(1,2),p(1,3),p(1,4)))then
c             point sur face frontiere on n'en tient pas compte
              print*,'POINT CRITIQUE 3D ',nue,'  SUR LA PEAU; ELLIMINE!'
              goto 100
            endif
          endif
        enddo
c       marque le point critique  pt 
        call thick(0.8)
        call drw3tx(0.26,0.,0)
        call ligh3(-1,-1,coul) 
        call ctrtxt(0.5,0.5)
        call txt3d(ptctyp,2,pt(1),pt(2),pt(3))
        call ctrtxt(0.,0.)
        call thick(0.01)
        print*,'Point critique 3D : "',ptctyp,'"  en ',pt,' nue=',nue
     +        ,' r1,r2,r3=',r1,r2,r3
      endif
      if(ptctyp.eq.'PS')then  !  point selle
c       trace les ligne speciales en  magenta
c       elles partent du point selle dans les directions des vecteurs propres
c       elles rejoignent les autres points critiques
        do i=-1,1,2  ! pour les 2 directions des vecteurs propres
c         p0= point de depart pour vecteur propre 1
          do k=1,dim
            p0(k)=pt(k)+i*vp1(k)
          enddo
          if(r1.lt.0.)then  ! entrante
            nbsens=-1
          else    ! sortante
            nbsens=1
          endif
          nue1=nue
          call drwlcur3(p0,nue1,ptf,ptoc,pto,dim,nbsens
     +         ,coord,som,voi,typ
     +         ,m(adrefe(pto)),nbs,nbe,solut2,nbcsol,nbsol,solut2,nbsol
     +         ,coul,m,xm,ptcur,aplcur,anfac,anelm,lmax,maxnbp,xyz,cofv
     +         ,solu_som)

c         p0= point de depart pour vecteur propre 2
          do k=1,dim
            p0(k)=pt(k)+i*vp2(k)
          enddo
          if(r2.lt.0.)then  ! entrante
            nbsens=-1
          else    ! sortante
            nbsens=1
          endif
          nue1=nue
          call drwlcur3(p0,nue1,ptf,ptoc,pto,dim,nbsens
     +         ,coord,som,voi,typ
     +         ,m(adrefe(pto)),nbs,nbe,solut2,nbcsol,nbsol,solut2,nbsol
     +         ,coul,m,xm,ptcur,aplcur,anfac,anelm,lmax,maxnbp,xyz,cofv
     +         ,solu_som)

c         p0= point de depart pour vecteur propre 3
          do k=1,dim
            p0(k)=pt(k)+i*vp3(k)
          enddo
          if(r3.lt.0.)then  ! entrante
            nbsens=-1
          else    ! sortante
            nbsens=1
          endif
          nue1=nue
          call drwlcur3(p0,nue1,ptf,ptoc,pto,dim,nbsens
     +         ,coord,som,voi,typ
     +         ,m(adrefe(pto)),nbs,nbe,solut2,nbcsol,nbsol,solut2,nbsol
     +         ,coul,m,xm,ptcur,aplcur,anfac,anelm,lmax,maxnbp,xyz,cofv
     +         ,solu_som)

        enddo
      endif
100   continue
      res=0  ! retour ok
      end
