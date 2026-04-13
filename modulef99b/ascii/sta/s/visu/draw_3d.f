      subroutine draw_3d(ptf,ptoc,obs
     +   ,coord,som,voi,typ,refs,refe,reff  
     +   ,nbs,nbe,flg,solut1,solut2,solut3,nbcsol,nbsol
     +   ,crit,bary,nfac,nelm,pocc,prov,lmax,pecur
     +   ,scoor,ssolu1,ssolu2,ssolu3,sncso,psolu,dim,m)

      integer m(*),ptf,ptoc,nbs,nbe,nbcsol(3),nbsol(3)
      integer lmax,pecur,dim
      real coord(dim,nbs),obs(3)
      real solut1(1,lmax),solut2(3,lmax),solut3(9,lmax)
      integer som(4,nbe),voi(4,nbe),typ(nbe),refs(nbs),flg(nbe)
      integer refe(nbe),reff(2,nbe)
      real crit(lmax)
      integer nfac(lmax),nelm(lmax),pocc(lmax),prov(lmax)
      real bary(3,lmax) ! barycentre des faces
      real scoor(dim,lmax),ssolu1(lmax),ssolu2(3,lmax),ssolu3(9,lmax)
      integer sncso(lmax)
      integer psolu,refff(10)
      include 'td2d.ins'
      external dicho
      integer dicho
c ======================================================================
      integer i,j,k,l,ptso(3),nbsom,nbso
      logical acc,bbool
      real x,y,z,val
      integer nusf(3,4) ! numero des 3 sommets d'une face 
      integer next3(3)
      integer p(4),minis,maxis
      real ss(4)
      integer typag(3) ! si solution alors c'est le type de la solution
                       ! else topologie 
      integer xnbs,nufac
      real xcoord(3,4),xsolut1(4),xsolut2(3,4),xsolut3(9,4)
      integer xvoi(4),xrefs(3)
      real ovalbas(maxbas)  ! valeurs des bases ordonnees
      integer onubas(maxbas)   ! numeros des bases
      real plans(4,6) ! equations des plans limitants la visualisation 
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data next3/2,3,1/
       
      if(itrsdb(1,ptf).ne.no_interprete.or.
     +   itrsdb(2,ptf).ne.no_interprete.or.
     +   itrsdb(3,ptf).ne.no_interprete)then   ! topo + solution (elm|som)
        do nbso=1,3
          ptso(nbso)=ptsolu(nbso,ptoc)
          if(ptso(nbso).gt.0.and.itrsdb(nbso,ptf).ne.no_interprete)then
            typag(nbso)=typage(ptso(nbso)) 
          else
            typag(nbso)=topologie
          endif
        enddo
      else   !  topologie seule
        do nbso=1,3
          ptso(nbso)=ptsolu(nbso,ptoc)
          typag(nbso)=topologie
        enddo
      endif
      if(sviso(ptf).eq.volumes_iso.and.typag(1).eq.solu_som)then ! iso_surfaces dans le volume 
        do i=1,nbvals(ptf)
          ovalbas(i)=valbas(i,ptf)
          onubas(i)=i
        enddo
        call heap(ovalbas,onubas,nbvals(ptf))
      endif
      call plans_vue(ptf,plans)
c      do i=1,5
c        print*,'plans_vue=',(plans(k,i),k=1,4)
c      enddo
      do 100 i=1,nbe   ! on met touts les elements a afficher en tableau 
        goto(1,3,3,1,5),typ(i)
1       continue
        call instxt(outfil,'DRAW_3D:ERREUR: Type inconnu')              #FR
c       call instxt(outfil,'DRAW_3D:ERREUR: Unknown type')              #GB
        call afftxt(outfil)
        print*,'draw_3d: type=',typ(i),' i=',i
        call dring
        goto 100

3       continue  ! segment | triangle 
          nbsom=typ(i)
          do l=1,nbsom ! pour les 3 sommets de la face 
            p(l)=som(l,i)
          enddo
          do j=1,5   ! pour chaque plan 
            bbool=.true.
            do l=1,nbsom ! pour les 3 sommets de la face 
              bbool=bbool.and.(coord(1,p(l))*plans(1,j)
     +                        +coord(2,p(l))*plans(2,j)
     +                        +coord(3,p(l))*plans(3,j)
     +                        +plans(4,j)).gt.0.
            enddo
            if(bbool)then
cx              print*,'DRAW_3D triangle exterieur au plan j=',j
cx     +              ,' plan=',(plans(l,j),l=1,4)
              goto 100 ! tous a l'exterieur du plan
            endif
          enddo
          nufac=0 ! numero de face a afficher
          call gen_tri(i,ptf,ptoc,ptso,obs,nufac
     +   ,coord,p,voi,nbsom,refs,refe,reff
     +   ,nbs,nbe,flg,solut1,solut2,solut3,nbcsol,nbsol
     +   ,crit,bary,nfac,nelm,pocc,prov,lmax,pecur
     +   ,scoor,ssolu1,ssolu2,ssolu3,sncso,psolu
     +   ,typag,elm_entier,dim)
          goto 100

5       continue  ! tetraedre 
          do j=1,5      ! pour chaque plan 
            bbool=.true.
            do l=1,4 ! pour les 4 sommets 
              x=coord(1,som(l,i))
              y=coord(2,som(l,i))
              z=coord(3,som(l,i))
              bbool=bbool.and.(x*plans(1,j)
     +                        +y*plans(2,j)
     +                        +z*plans(3,j)
     +                        +plans(4,j).gt.0.)
            enddo
            if(bbool)goto 100 ! tous a l'exterieur 
          enddo
          xnbs=0
          if(sviso(ptf).eq.volumes_iso.and.typag(1).eq.solu_som)then ! iso_surfaces dans le volume 
c           on trace les surfaces isovaleurs pour les valeurs des bases
            minis=maxiso 
            maxis=0
            do l=1,4 ! pour les 4 sommets 
              ss(l)=solut1(1,som(l,i)) ! solution aux sommets 
              k=dicho(tviso(1,ptf),nbciso(ptf),ss(l))
              minis=min(minis,k)
              maxis=max(maxis,k)
            enddo
            minis=max(1,minis) 
            maxis=max(minis,min(maxis+1,nbciso(ptf)))
            do j=minis,maxis-1 ! pour chaque isovaleurs = base on fabrique la surface iso
              val=tviso(j,ptf)
              k=dicho(ovalbas,nbvals(ptf),val)
              if(valbas(onubas(k),ptf).eq.val)then ! si la valeur de l'iso = valeur d'une base
                call v_tetra(ptf,val,som(1,i),coord
     +           ,ss,nbs,xcoord,xnbs)
                if(xnbs.ge.3)then ! facette a 3 cotes
                  nufac=0 ! numero de face a afficher
                  nbsom=3
                  do l=1,3
                    p(l)=l
                    xrefs(l)=0
                  enddo
                  do k=1,4
                    xvoi(k)=1
                    xsolut1(k)=val
                  enddo
                  call gen_tri(-i,ptf,ptoc,ptso,obs,nufac
     +           ,xcoord,p,xvoi,nbsom,xrefs,refe(i),reff(1,i)
     +           ,xnbs,1,flg(i),xsolut1,xsolut2,xsolut3,1,3
     +           ,crit,bary,nfac,nelm,pocc,prov,lmax,pecur
     +           ,scoor,ssolu1,ssolu2,ssolu3,sncso,psolu
     +           ,solu_som,elm_vol_iso,dim)
                endif
                if(xnbs.eq.4)then ! facette a 4 cotes on la decoupe en 2 facette a 3 cotes
                  nufac=0 ! numero de face a afficher
                  nbsom=3
                  p(1)=1
                  p(2)=3
                  p(2)=4
                  do l=1,3
                    xrefs(l)=0
                  enddo
                  do k=1,4
                    xvoi(k)=1
                    xsolut1(k)=val
                  enddo
                  call gen_tri(-i,ptf,ptoc,ptso,obs,nufac
     +           ,xcoord,p,xvoi,nbsom,xrefs,refe(i),reff(1,i)
     +           ,xnbs,1,flg(i),xsolut1,xsolut2,xsolut3,1,4
     +           ,crit,bary,nfac,nelm,pocc,prov,lmax,pecur
     +           ,scoor,ssolu1,ssolu2,ssolu3,sncso,psolu
     +           ,solu_som,elm_vol_iso,dim)
                endif
              endif
            enddo
          endif
          if(cutbd(ptf).eq.coupe.and.modcut(ptf).ne.transpar_cut)then
c           affichage de la section des tetraedres par le plan de coupe
            call cut_tetra(ptf,ptoc,i,som,coord,solut1,solut2,solut3
     +      ,nbs,nbe,nbcsol,nbsol,typag,xcoord,xsolut1,xsolut2,xsolut3
     +      ,xnbs,nbso,refe)
c            do nbso=1,3
c              ptso(nbso)=ptsolu(nbso,ptoc)
c              if(ptso(nbso).gt.0.and.itrsdb(nbso,ptf).ne.no_interprete)
c     +        then
                if(xnbs.ge.3)then
                  if(pecur.ge.lmax)then
                    call instxt(outfil,'DRAW_3D: PLUS de place PECUR')  #FR
c                   call instxt(outfil,'DRAW_3D: No more room  PECUR')  #GB
                    call afftxt(outfil)
                    print*,'DRAW_3D: PLUS de place PECUR=',pecur
                    return
                  endif
                  pecur=pecur+1
                  nelm(pecur)=xnbs        ! type de l'element (triangle | quadrangle)
                  nfac(pecur)=typag(1)+10*typag(2)+100*typag(3) ! typage ( solu_elm | solu_som) code pour les 3 solutions
                  pocc(pecur)=-(psolu+1)
                  if(itrsdb(2,ptf).eq.deformee)then
                    prov(pecur)=deformee
                  else
                    prov(pecur)=elm_section
                  endif
                  do k=1,3
                    bary(k,pecur)=0.
                  enddo
                  do nbso=1,3
                  if(typag(nbso).eq.solu_elm)then
                    if(psolu.ge.lmax)then
                      call instxt(outfil,'DRAW_3D:PLUS de place PSOLU') #FR
c                     call instxt(outfil,'DRAW_3D:No more room  PSOLU') #GB
                      call afftxt(outfil)
                      print*,'DRAW_3D: PLUS de place PSOLU=',psolu
                      return
                    endif
                    do l=1,nbcsol(nbso)
                      if(nbso.eq.1)then
                        ssolu1(psolu+1)=xsolut1(l)
                      elseif(nbso.eq.2)then
                        ssolu2(l,psolu+1)=xsolut2(l,1)
                      elseif(nbso.eq.3)then
                        ssolu3(l,psolu+1)=xsolut3(l,1)
                      endif
                    enddo
                  endif
                  enddo
                  sncso(psolu+1)=nbcsol(1)+10*nbcsol(2)+100*nbcsol(3) ! codage du nombre de champs de la solution
                  do j=1,xnbs
                    if(psolu.ge.lmax)then
                      call instxt(outfil,'DRAW_3D:PLUS de place PSOLU') #FR
c                     call instxt(outfil,'DRAW_3D:No more room  PSOLU') #GB
                      call afftxt(outfil)
                      print*,'DRAW_3D: PLUS de place PSOLU=',psolu
                      return
                    endif
                    psolu=psolu+1
                    do k=1,3
                      scoor(k,psolu)=xcoord(k,j)
                      bary(k,pecur)=bary(k,pecur)+xcoord(k,j)
                    enddo
                    do nbso=1,3
                    if(typag(nbso).eq.solu_som)then
                      do l=1,nbcsol(nbso)
                        if(nbso.eq.1)then
                          ssolu1(psolu)=xsolut1(j)
                        elseif(nbso.eq.2)then
                          ssolu2(l,psolu)=xsolut2(l,j)
                        elseif(nbso.eq.3)then
                          ssolu3(l,psolu)=xsolut3(l,j)
                        endif
                      enddo
                    endif
                    enddo
                    sncso(psolu)=nbcsol(1)+10*nbcsol(2)+100*nbcsol(3)   ! codage du nombre de champs de la solution
                  enddo
                  do k=1,3
                    bary(k,pecur)=bary(k,pecur)/xnbs
                  enddo
c                 criter de tri: distance a l'observateur  
                  crit(pecur)=(bary(1,pecur)-obs(1))**2
     +                     +(bary(2,pecur)-obs(2))**2
     +                     +(bary(3,pecur)-obs(3))**2
c                print*,'draw_3d: pecur=',pecur,' crit=',crit(pecur)
                endif
c              endif
c            enddo   ! de nbso
          endif
          if(qvoir(ptf).ne.pas_peau
     +    .or.modcut(ptf).ne.section_cut
     +    .or.itrsdb(2,ptf).eq.deformee)then
c           affichage des faces frontieres du tetraedre
            k=0
            do j=1,4 ! pour les 4 faces 
              acc=.false.
              call dc_reff(reff(1,i),refff)   ! decodage des reff
              if(voi(j,i).eq.0)then ! faces peau 
                acc=.true.
                if(k.eq.0.and.itrsdb(2,ptf).eq.vecteur)then   !  on sauve l'adresse de generation dans nelm
                  if(ptlcur(ptoc).gt.0)then    ! solution aux sommets
                    m(ptlcur(ptoc)+i-1)=pecur+1   !  ptlcur pointe sur aplcur
                  endif
                endif
                k=k+1
              elseif(refe(i).ne.refe(abs(voi(j,i))) ! limite entre sous domaines 
     +              .or. refff(6+j) .ne. 0 )then ! reference sur la face j
                acc=.true.
              endif
              if(acc)then
                do l=1,3 ! pour les 3 sommets de la face j 
                  p(l)=som(nusf(l,j),i)
                enddo
                nufac=j ! numero de face a afficher
                nbsom=3
                call gen_tri(i,ptf,ptoc,ptso,obs,nufac
     +          ,coord,p,voi,nbsom,refs,refe,reff
     +          ,nbs,nbe,flg,solut1,solut2,solut3,nbcsol,nbsol
     +          ,crit,bary,nfac,nelm,pocc,prov,lmax,pecur
     +          ,scoor,ssolu1,ssolu2,ssolu3,sncso,psolu
     +          ,typag,elm_entier,dim)
              else ! tetraedre interne 
              endif
            enddo
          endif
100   continue
      end

