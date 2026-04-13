      subroutine critical2( ptf,pto,ptoc,dim
     +      ,coord,som,voi,typ,nbs,nbe
     +      ,solut2,nbcsol,nbsol,coul1,coul2
     +      ,ptcur,aplcur,anfac,anelm,lmax,cofv,trac,isi)
      integer ptf,pto,ptoc,nbs,nbe,dim,nbcsol,nbsol,coul1,coul2,lmax
      real coord(dim,nbs),solut2(nbcsol,nbsol),cofv
      integer som(4,nbe),voi(4,nbe),typ(nbe),trac,isi
      integer ptcur(nbe),aplcur(lmax),anfac(lmax),anelm(lmax)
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
c     isi =1 | 2 selon le vecteur propre choisi pour le tenseur
      include 'td2d.ins'
      include 'bds.ins'
c ======================================================================
      integer nbsom,k,l,nue,nuf
      real p(3,4),vv(3,4)
      real tt(9,3)
      integer res
      integer na,nr,fa,fr,pc,ps,o0,o1
      parameter(na=1,nr=2,fa=3,fr=4,pc=5,ps=6,o0=0,o1=10)
      integer nusf(3,4) ! numero des 3 sommets d'une face 
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      
      nbsom=3
      do nue=1,nbe
        goto(1,2,3,4,5),typ(nue)
1       continue
         call instxt(outfil,'CRITICAL2:ERREUR: Type inconnu')           #FR
c        call instxt(outfil,'CRITICAL2:ERROR: Unknown type')            #GB
         call afftxt(outfil)
         call dring
         print*,'CRITICAL2:ERREUR: Type inconnu=',typ(nue),' nue=',nue
        goto 100

2       continue  ! segment 
        goto 100

3       continue  ! triangle 
          nuf=4
          do l=1,3  ! pour les 3 sommets
            do k=1,dim
c             sommets du triangle
              p(k,l)=coord(k,som(l,nue))
            enddo
            if(trac.eq.vecteur)then
              do k=1,dim
c               vitesse aux sommets
                vv(k,l)=solut2(k,som(l,nue))
              enddo
            else
              do k=1,nbcsol
c               tenseur aux sommets
                tt(k,l)=solut2(k,som(l,nue))
              enddo
            endif
          enddo
          call criticaltri( ptf,pto,ptoc,dim
     +      ,coord,som,voi,typ,nbs,nbe
     +      ,solut2,nbcsol,nbsol,coul1,coul2
     +      ,ptcur,aplcur,anfac,anelm,lmax
     +      ,p,vv,tt,nue,nuf,res,cofv,trac,isi)
          if(res.ne.0)return   ! si mauvais retour
          goto 100

4       continue  ! quadrangle
           print*,'CRITICAL2 QUADRANGLE CAS NON IMPLEMENTE'
           goto 100

5       continue  ! tetraedre
c         points critiques sur les faces de peau du tetraedre
          do nuf=1,4   ! pour les 4 faces
            if(voi(nuf,nue).eq.0)then  ! la face nuf du tetraedre est frontiere
              do l=1,3
                do k=1,dim
c                 sommets du triangle
                  p(k,l)=coord(k,som(nusf(l,nuf),nue))
                enddo
                if(trac.eq.vecteur)then
                  do k=1,dim
c                   vitesse aux sommets
                    vv(k,l)=solut2(k,som(nusf(l,nuf),nue))
                  enddo
                else
                  do k=1,nbcsol
c                   tenseur aux sommets
                    tt(k,l)=solut2(k,som(nusf(l,nuf),nue))
                  enddo
                endif
              enddo
c              print*,'CRITICAL2: tetraedre nue=',nue,' nuf=',nuf
               call criticaltri( ptf,pto,ptoc,dim
     +           ,coord,som,voi,typ,nbs,nbe
     +           ,solut2,nbcsol,nbsol,coul1,coul2
     +           ,ptcur,aplcur,anfac,anelm,lmax
     +           ,p,vv,tt,nue,nuf,res,cofv,trac,isi)
               if(res.ne.0)return   ! si mauvais retour
            endif
          enddo
c         points critiques dans le tetraedre
          if(qvoir(ptf).eq.peau_traits)then
            do l=1,4
              do k=1,dim
c               sommets du tetraedre  nue
                p(k,l)=coord(k,som(l,nue))
              enddo
              if(trac.eq.vecteur)then
                do k=1,dim
c                 vitesse aux sommets du tetraedre
                  vv(k,l)=solut2(k,som(l,nue))
                enddo
              else
                do k=1,nbcsol
c                 tenseur aux sommets
                  tt(k,l)=solut2(k,som(l,nue))
                enddo
              endif
            enddo
            call criticaltet( ptf,pto,ptoc,dim
     +        ,coord,som,voi,typ,nbs,nbe
     +        ,solut2,nbcsol,nbsol,coul2
     +        ,ptcur,aplcur,anfac,anelm,lmax
     +        ,p,vv,tt,nue,res,cofv,trac,isi)
            if(res.ne.0)return   ! si mauvais retour
          endif
100     continue
      enddo
      end
