      subroutine gen_tri(i,ptf,ptoc,ptso,obs,nufac
     +   ,coord,p,voi,nbsom,refs,refe,reff
     +   ,nbs,nbe,flg,solut1,solut2,solut3,nbcsol,nbsol
     +   ,crit,bary,nfac,nelm,pocc,prov,lmax,pecur
     +   ,scoor,ssolu1,ssolu2,ssolu3,sncso,psolu
     +   ,typag,pro,dim)
      include 'td2d.ins'
      integer i ! numero d'element
                ! i < 0 --> facette creer iso-surfaciques
      integer ptf,ptoc,ptso(3),nbsom,nbs,nbe,nbcsol(3),nbsol(3),lmax
     +    ,pecur,nufac,dim
      real coord(3,nbs),obs(3)
      real solut1(1,*),solut2(3,*),solut3(9,*)
      integer p(4),voi(4,nbe),refs(nbs),flg(nbe)
      integer refe(nbe),reff(2,nbe)
      real crit(lmax)
      integer nfac(lmax),nelm(lmax),pocc(lmax),prov(lmax)
      real bary(3,lmax) ! barycentre des faces
      real scoor(3,lmax),ssolu1(lmax),ssolu2(3,lmax),ssolu3(9,lmax)
      integer sncso(lmax)
      integer psolu,typag(3),pro
c ======================================================================
      integer xnbs,j,jj,k,l,nbso
      real xcoord(3,4),xsolut1(4),xsolut2(3,4),xsolut3(9,4)
      real xbary(3)
      integer neg,kk,xfin,xdeb,is,nbsomin,nbsomax
      real puis(4)


      if(cutbd(ptf).eq.coupe)then
        do l=1,maxref
          if(filtref(l,ptf).eq.fin)           return
          if(filtref(l,ptf).eq.tous)          goto 222
          if(filtref(l,ptf).eq.refe(abs(i)) ) goto 222
        enddo 
        return
      endif
222   continue
                       
      xdeb=1
      if(itrsdb(2,ptf).eq.deformee)then
        xfin=2
        if(qvoir(ptf).eq.pas_peau)then
          xdeb=2
        endif
      else
        xfin=1
      endif
 
      do kk=xdeb,xfin
       neg=nbsom
       if(cutbd(ptf).eq.coupe.and.modcut(ptf).ne.section_cut)then
        do j=1,nbsom
          puis(j)=planco(4,ptf)
          if(kk.eq.2)then   ! deformee 
            do k=1,3
              if(typag(2).eq.solu_elm)then
                puis(j)=puis(j)+planco(k,ptf)*
     +     (coord(k,p(j))+solut2(k,p(1))*cofdef(ptf)*(10.**echdef(ptf)))
              elseif(typag(2).eq.solu_som)then
                puis(j)=puis(j)+planco(k,ptf)*
     +     (coord(k,p(j))+solut2(k,p(j))*cofdef(ptf)*(10.**echdef(ptf)))
              endif
            enddo
          else
            do k=1,3
              puis(j)=puis(j)+planco(k,ptf)*coord(k,p(j))
            enddo
          endif
          if(puis(j).gt.0.)then  ! devant le plan de coupe)
            neg=neg-1
          endif
        enddo
       endif
       if(neg.eq.nbsom)then ! il n'y a pas intersection et il est derriere le plan 
        if(pecur.ge.lmax)then
          call instxt(outfil,'GEN_TRI: PLUS de place PECUR')            #FR
c         call instxt(outfil,'GEN_TRI: NO more room PECUR')             #GB
          call afftxt(outfil)
          print*,'GEN_TRI:PLUS de place PECUR =',pecur
          return
        endif
        pecur=pecur+1
        prov(pecur)=pro
        if(i.gt.0.and.kk.eq.1)then     ! element normal 
          nelm(pecur)=i            ! numero d'element
          nfac(pecur)=nufac        ! numero de la face
          pocc(pecur)=ptoc         ! pointeur sur occurence 
        else       ! i < 0 --> facette creer iso-surfaciques 
          if(kk.eq.2)then   ! deformee
            prov(pecur)=deformee
            nelm(pecur)=i            ! numero d'element
            nfac(pecur)=nufac        ! tout l'element
            pocc(pecur)=ptoc         ! pointeur sur occurence 
          else
            nelm(pecur)=nbsom
            nfac(pecur)=typag(1)
            pocc(pecur)=-(psolu+1)
          endif
        endif
        do k=1,3
          bary(k,pecur)=0.
        enddo
        do j=1,nbsom
          if(i.lt.0)then 
c           i < 0 --> facette creer iso-surfaciques 
            if(psolu.ge.lmax)then
              call instxt(outfil,'GEN_TRI:PLUS de place PSOLU')         #FR
c             call instxt(outfil,'GEN_TRI:NO more room PSOLU')          #GB
              call afftxt(outfil)
              print*,'GEN_TRI:PLUS de place PSOLU =',psolu
              return
            endif
            psolu=psolu+1
          endif
          do k=1,3
            if(i.lt.0)then         ! i < 0 --> facette creer iso-surfaciques 
              scoor(k,psolu)=coord(k,p(j))
            endif
            if(kk.eq.2)then   ! deformee   
              if(typag(2).eq.solu_elm)then
c                scoor(k,psolu)=coord(k,p(j))
c     +                 +solut2(k,p(1))*cofdef(ptf)*(10.**echdef(ptf))
                bary(k,pecur)=bary(k,pecur)+coord(k,p(j))
     +                  +solut2(k,p(1))*cofdef(ptf)*(10.**echdef(ptf))
              elseif(typag(2).eq.solu_som)then
c                scoor(k,psolu)=coord(k,p(j))
c     +                  +solut2(k,p(j))*cofdef(ptf)*(10.**echdef(ptf))
                bary(k,pecur)=bary(k,pecur)+coord(k,p(j))
     +                   +solut2(k,p(j))*cofdef(ptf)*(10.**echdef(ptf))
              endif
            else
              bary(k,pecur)=bary(k,pecur)+coord(k,p(j))
            endif
          enddo
          if(i.lt.0)then       
c           i < 0 --> facette creer iso-surfaciques
            do l=1,nbcsol(1)
              if(typag(1).eq.solu_elm)then
                ssolu1(psolu)=solut1(l,p(1))
              elseif(typag(1).eq.solu_som)then
                ssolu1(psolu)=solut1(l,p(j))
              endif
            enddo
            sncso(psolu)=nbcsol(1)
          endif
        enddo
        do k=1,3     ! bary centre
          bary(k,pecur)=bary(k,pecur)/nbsom
        enddo
c       criter de tri: distance a l'observateur  
        crit(pecur)=(bary(1,pecur)-obs(1))**2
     +             +(bary(2,pecur)-obs(2))**2
     +             +(bary(3,pecur)-obs(3))**2
c         print*,'gen_tri 1: pecur=',pecur,' crit=',crit(pecur)
       elseif(neg.gt.0)then ! intersection possible avec le plan  
         if(kk.eq.1)then
           nbsomin=1
           nbsomax=3
           if(itrsdb(2,ptf).eq.deformee)then
             is=2
           else
             is=1
           endif
         else    ! deformee
           nbsomin=2
           nbsomax=2
           is=1
         endif
         call cut_triang(i,nbsom,ptso,puis,p,xbary,coord
     +     ,solut1,solut2,solut3
     +     ,nbs,typag,nbcsol,nbsol
     +     ,xcoord,xsolut1,xsolut2,xsolut3,xnbs,3,nbso)
c         do nbso=nbsomin,nbsomax,is
c         do nbso=1,3
c          if(ptso(nbso).gt.0.and.itrsdb(nbso,ptf).ne.no_interprete)then
            if(xnbs.gt.2)then
              pecur=pecur+1
              nelm(pecur)=xnbs
              pocc(pecur)=-(psolu+1)
              prov(pecur)=pro
              nfac(pecur)=typag(1)+10*typag(2)+100*typag(3) ! typage ( solu_elm | solu_som) code pour les 3 solutions
              if(kk.eq.1)then
                do k=1,3
                  bary(k,pecur)=xbary(k)
                enddo
              else   ! deformee 
                prov(pecur)=deformee
                do k=1,3
                  bary(k,pecur)=0.     ! bary de la deformee 
                enddo
              endif
              do nbso=1,3
              if(typag(nbso).eq.solu_elm)then
                do l=1,nbcsol(nbso)
                  if(nbso.eq.1)then
                    ssolu1(psolu+1)=xsolut1(l)
                  elseif(nbso.eq.2)then
                    ssolu2(l,psolu+1)=xsolut2(l,1)
                  elseif(nbso.eq.3)then
                    ssolu3(l,psolu+1)=xsolut3(l,1)
                  endif
                enddo
                sncso(psolu+1)=nbcsol(nbso)
              endif
              enddo
              do jj=1,xnbs
                psolu=psolu+1
                do k=1,3
                  if(kk.eq.2)then ! deformee 
                    if(typag(2).eq.solu_elm)then
                      scoor(k,psolu)=xcoord(k,jj)
     +                     +xsolut2(k,1)*cofdef(ptf)*(10.**echdef(ptf))
                      bary(k,pecur)=bary(k,pecur)+scoor(k,psolu)   ! bary de la deformee 
                    elseif(typag(2).eq.solu_som)then
                      scoor(k,psolu)=xcoord(k,jj)
     +                     +xsolut2(k,jj)*cofdef(ptf)*(10.**echdef(ptf))
c                      print*,'  gen_tri: xcoord(',k,')=',xcoord(k,jj)
c     +                 ,' xsolut1(',k,')=',xsolut1(jj)
                      bary(k,pecur)=bary(k,pecur)+scoor(k,psolu)   ! bary de la deformee 
                    endif
                  else
                    scoor(k,psolu)=xcoord(k,jj)
                  endif
                enddo
                do nbso=1,3
                if(typag(nbso).eq.solu_som)then
                 do l=1,nbcsol(nbso)
                   if(nbso.eq.1)then
                     ssolu1(psolu)=xsolut1(jj)
                   elseif(nbso.eq.2)then
                     ssolu2(l,psolu)=xsolut2(l,jj)
                   elseif(nbso.eq.3)then
                     ssolu3(l,psolu)=xsolut3(l,jj)
                   endif
                 enddo
c                 sncso(psolu)=nbcsol(nbso)
                endif
                enddo
                sncso(psolu)=nbcsol(1)+10*nbcsol(2)+100*nbcsol(3)   ! codage du nombre de champs de la solution
              enddo
              if(kk.eq.2)then    ! bary de la deformee 
                do k=1,3
                  bary(k,pecur)=bary(k,pecur)/xnbs
                enddo
              endif
c             criter de tri: distance a l'observateur  
c              print*,'gen_tri 2: pecur=',pecur,' kk=',kk,' xnbs=',xnbs
c              print*,'gen_tri 2: pecur=',pecur,' xbary=',xbary
c     +         ,' nbcsol=',nbcsol
c              print*,'gen_tri 2: pecur=',pecur
c     +              ,' bary=',(bary(k,pecur),k=1,3)
              crit(pecur)=(bary(1,pecur)-obs(1))**2
     +              +(bary(2,pecur)-obs(2))**2
     +              +(bary(3,pecur)-obs(3))**2
c              print*,'gen_tri 2: pecur=',pecur,' crit=',crit(pecur)
            endif
c          endif
c         enddo  ! de nbso
       endif
      enddo
      end
