      subroutine aff_elm2(ptf,ptoc
     +   ,coord,som,voi,typ,refs,refe,reff,nume,num
     +   ,nbs,nbe,flg,solut1,solut2,solut3,nbcsol,nbsol,dim,typag
     +   ,attv,xpto,xnbs,xnbe,xsom,xcoor,nbso )
      integer ptf,ptoc,nbs,nbe,nbcsol(3),nbsol(3),dim,typag(3)
      real coord(dim,nbs)
      real solut1(1,*)     ! scalaire     solut1(nbcsol(1),nbsol(1))
      real solut2(2,*)     ! vectorielle  solut2(nbcsol(2),nbsol(2))
      real solut3(4,*)     ! tensorielle  solut3(nbcsol(3),nbsol(3))
      integer som(4,nbe),voi(4,nbe),typ(nbe),refs(nbs),flg(nbe)
      integer refe(nbe),reff(2,nbe)
      integer nume(nbe),num(nbs)
      integer xpto,xnbs,xnbe,nbso
      integer xsom(4,xnbe)
      real xcoor(2,xnbs)
      include 'td2d.ins'
      integer attv(4,maxiso+maxbas+2)
      integer dicho,getbit
      external drwseg2,dicho,getbit
c ======================================================================
      integer pto
      real ss(4),bary(2),p2(2)
      real pp(2,4),pp0(2,4),ppi(2,4),px(4),py(4)
      integer k,l,ll,minis,maxis,lbuf,p(4),nue,refff(10)
      character*16 buf
      integer colfnd,coltxt,nbsom,coul,coult
      integer neg
      real puis(4),cosinu,sinus,pu
      integer mulcol
      parameter(mulcol=17)   ! pour modulo des couleurs
      integer nusa(2,3) ! numero des 2 sommets de l'arete d'un triangle
      integer nusa4(2,4) ! numero des 2 sommets de l'arete d'un quadrangle
      integer nusf(3,4) ! numero des 3 sommets d'une face 
      integer next3(3)

      data nusa/1,2 ,2,3 ,3,1/
      data nusa4/1,2 ,2,3 ,3,4 ,4,1/
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data next3/2,3,1/

      pto=ptobj(ptoc)
      if(affichage.eq.generation)then  ! calcul de la rotation pour ramener les points sur OX 
        cosinu=planco(2,ptf)
        sinus= planco(1,ptf)
        xnbe=0
        xnbs=0
      endif
      call  colbut(ptecran,colfnd,coltxt)
      if(nbcolo.gt.8)then
        coult=tciso(mod(mulcol*ptoc,nbciso(ptf))+1,ptf)
        if(coult.eq.colfnd)then
          coult=coult+1
        endif
      else
        coult=coltrt(ptf)
      endif
      call ligh3(-1,-1,coult)

      do  nue=1,nbe   ! on affiche touts les elements
        call dc_reff(reff(1,nue),refff)   ! decodage des reff
c        if(typobj(pto).eq.'fonc')goto 222
        do l=1,maxref
          if(filtref(l,ptf).eq.tous.or.refe(nue).eq.filtref(l,ptf))then
            goto 222        ! on l'affiche 
          elseif(filtref(l,ptf).eq.fin)then
            goto 100           ! fin de la liste des elements affichables 
          endif
        enddo 
        goto 100
222     continue
        goto(1,2,3,1,1),typ(nue)
1       continue
        call instxt(outfil,'AFF_ELM2:ERREUR: Type inconnu')             #FR
c       call instxt(outfil,'AFF_ELM2:ERROR: Unknown Type')              #GB
         call afftxt(outfil)
         print*,' type=',typ(nue),' nue=',nue
         call dring
         goto 100

2       continue  ! segment 
        if(affichage.eq.proximite
     + .or.affichage.eq.designation
     + .or.affichage.eq.generation)then
          goto 100
        endif
c       ppi = points initiaux non deformes et non shrinkes
c       pp0 = points initiaux deformes et non shrinkes
c       pp  = points initiaux deformes et shrinkes
        nbsom=2
        do l=1,nbsom
          p(l)=som(l,nue)         ! numero des sommets 
        enddo
        do k=1,dim
          bary(k)=0.
        enddo
c       ppi = points initiaux non deformes et non shrinkes
c       pp0 = points initiaux deformes et non shrinkes
c       pp  = points initiaux deformes et shrinkes
        do l=1,nbsom
          do k=1,dim                
            ppi(k,l)=coord(k,p(l))  
            pp0(k,l)=ppi(k,l)
            pp(k,l)=pp0(k,l)
            bary(k)=bary(k)+pp0(k,l)   ! bary centre de la deformee
          enddo
        enddo
        do k=1,dim
          bary(k)=bary(k)/nbsom
        enddo
        call draw3(drwtra(ptf))
!        call ligh3(-1,-1,coult)
        call ligh3(-1,-1,coltrt(ptf))
        call thick(0.4)
        if(shrink(ptf).gt.0.)then
          call mov2to((1.-shrink(ptf))*coord(1,som(1,nue))
     +       +shrink(ptf)*(coord(1,som(1,nue))+coord(1,som(2,nue)))/2.
     +               ,(1.-shrink(ptf))*coord(2,som(1,nue))
     +       +shrink(ptf)*(coord(2,som(1,nue))+coord(2,som(2,nue)))/2. )
          call lin2to((1.-shrink(ptf))*coord(1,som(2,nue))
     +       +shrink(ptf)*(coord(1,som(1,nue))+coord(1,som(2,nue)))/2.
     +               ,(1.-shrink(ptf))*coord(2,som(2,nue))
     +       +shrink(ptf)*(coord(2,som(1,nue))+coord(2,som(2,nue)))/2. )
        else
          call mov2to(coord(1,som(1,nue)),coord(2,som(1,nue)))
          call lin2to(coord(1,som(2,nue)),coord(2,som(2,nue)))
        endif
        call thick(0.01)
        call ligh3(-1,-1,coult)
        goto 200   ! affichage reference ...

3       continue  ! triangle 
        if(affichage.eq.proximite.or.affichage.eq.designation)then
          goto 100
        endif

        nbsom=3
        do l=1,nbsom
          p(l)=som(l,nue)         ! numero des sommets 
        enddo
        do k=1,dim
          bary(k)=0.
        enddo
c       ppi = points initiaux non deformes et non shrinkes
c       pp0 = points initiaux deformes et non shrinkes
c       pp  = points initiaux deformes et shrinkes
        do l=1,nbsom
          do k=1,dim                
            ppi(k,l)=coord(k,p(l))  
            if(itrsdb(2,ptf).eq.deformee)then
              if(typag(2).eq.solu_som)then  ! solution aux sommets 
                pp0(k,l)=ppi(k,l)+solut2(k,p(l))
     +                              *cofdef(ptf)*(10.**echdef(ptf))
              elseif(typag(2).eq.solu_elm)then  ! solution aux elements
                pp0(k,l)=ppi(k,l)+solut2(k,nue)
     +                               *cofdef(ptf)*(10.**echdef(ptf))
              endif
            else
              pp0(k,l)=ppi(k,l)
            endif
            bary(k)=bary(k)+pp0(k,l)   ! bary centre de la deformee
          enddo
        enddo
        do k=1,dim
          bary(k)=bary(k)/nbsom
        enddo
        if(shrink(ptf).gt.0.)then
          do l=1,nbsom
            if(getbit(flg(nue),l).eq.oui)then
              ll=l-1
              if(ll.lt.1)ll=nbsom
              if(getbit(flg(nue),ll).eq.oui)then
               do k=1,dim
                 pp(k,l)=(1.-shrink(ptf))*pp0(k,l)+shrink(ptf)*bary(k)
               enddo
              else
                do k=1,dim        ! pp points initiaux deformes et shrinkes
                  pp(k,l)=(1.-shrink(ptf))*pp0(k,l)
     +                 +shrink(ptf)*(pp0(k,l)+pp0(k,ll))/2.
                enddo
              endif
            else
              ll=l+1
              if(ll.gt.nbsom)ll=1
              do k=1,dim
                pp(k,l)=(1.-shrink(ptf))*pp0(k,l)
     +                 +shrink(ptf)*(pp0(k,l)+pp0(k,ll))/2.
              enddo
            endif
          enddo
        else
          do l=1,nbsom
            do k=1,dim
              pp(k,l)=pp0(k,l)
            enddo
          enddo
        endif

        if(itrsdb(1,ptf).eq.isovaleurs)then
          if(affichage.eq.oui)then
            if(typag(1).eq.solu_som)then  ! solution aux sommets 
              minis=maxiso
              maxis=0
              do l=1,nbsom  ! pour tous les sommets de l'element 
                ss(l)=solut1(1,p(l)) 
                k=dicho(tviso(1,ptf),nbciso(ptf),ss(l))
                minis=min(minis,k)
                maxis=max(maxis,k)
              enddo
              maxis=min(maxis+1,nbciso(ptf)) ! car dicho donne l'index inferieur
              if(filiso(ptf).eq.traits_iso.or.nbcolo.le.8)then
c              trace des iso au trait sur pp  = points initiaux deformes et shrinkes
               call tisop1(pp,ss,2,nbsom,tviso(1,ptf)
     +         ,attv,minis,maxis,drwseg2)
              else 
c               iso remplissage sur pp  = points initiaux deformes et shrinkes
                call pois3d(pp,ss,2,nbsom,tviso(1,ptf)
     +          ,minis,maxis,tciso(1,ptf))
              endif
            elseif(typag(1).eq.solu_elm)then  ! solution aux elements
              k=dicho(tviso(1,ptf),nbciso(ptf),solut1(1,nue))
              do l=1,nbsom
                px(l)=pp(1,l)
                py(l)=pp(2,l)
              enddo
              if(nbcolo.gt.8)then
                call poly2f(px,py,nbsom,tciso(k,ptf),coult,0)
              else
                call poly2f(px,py,nbsom,colfnd,colfnd,0)
              endif
            endif
          elseif(affichage.eq.generation)then
            do l=1,nbsom
              ss(l)=solut1(1,p(l)) 
              puis(l)=planco(3,ptf)
              do k=1,dim
                puis(l)=puis(l)+planco(k,ptf)*coord(k,p(l))
              enddo
            enddo
            neg=0
            do l=1,nbsom
              if(puis(l)*puis(next3(l)).lt.0.)then
c                 un point d'intersection                        
                pu=abs(puis(l))+abs(puis(next3(l)))
                neg=neg+1
                xsom(neg,xnbe+1)=xnbs+neg
                do k=1,dim
                   xcoor(k,xnbs+neg)=(1./pu)*
     +                  ( abs(puis(next3(l)))*coord(k,p(l))
     +                   +abs(puis(l))*coord(k,p(next3(l))) )
                enddo
c               rotation des coordonnees ( on les ramenes sur OX )
                xcoor(1,xnbs+neg)= xcoor(1,xnbs+neg)*cosinu
     +                            +xcoor(2,xnbs+neg)*sinus
c               solution en y
                if(typag(1).eq.solu_som)then  ! generation solution aux sommets 
                  xcoor(2,xnbs+neg)=(1./pu)*
     +                  ( abs(puis(next3(l)))*ss(l)
     +                   +abs(puis(l))*ss(next3(l)) )
                elseif(typag(1).eq.solu_elm)then  ! solution aux elements
                  xcoor(2,xnbs+neg)=solut1(1,nue)
                endif
                do k=1,2
                  extrem(1,k,xpto)=
     +                min(extrem(1,k,xpto),xcoor(k,xnbs+neg))
                  extrem(2,k,xpto)=
     +                     max(extrem(2,k,xpto),xcoor(k,xnbs+neg))
                enddo
              endif
            enddo
            if(neg.ge.2)then
              xnbs=xnbs+neg
              xnbe=xnbe+1 ! car il y a eu intersections 
            endif
            goto 100
          endif
        endif

        if(affichage.eq.generation)goto 100     

        if(itrsdb(2,ptf).eq.vecteur)then
          call ligh3(-1,-1,coult)
          call draw3(drwvct(ptf))
          if(typag(2).eq.solu_som)then  ! solution aux sommets 
            do l=1,nbsom    ! trace des fleches 
              p2(1)=ppi(1,l)
     +            +solut2(1,p(l))*cofvct(ptf)*(10.**echvct(ptf))
              p2(2)=ppi(2,l)
     +             +solut2(2,p(l))*cofvct(ptf)*(10.**echvct(ptf))
              call flec2(ppi(1,l),p2,ptf,1)    ! trace la fleche
            enddo
          elseif(typag(2).eq.solu_elm)then  ! solution aux elements
            p2(1)=bary(1)+solut2(1,nue)*cofvct(ptf)*(10.**echvct(ptf))
            p2(2)=bary(2)+solut2(2,nue)*cofvct(ptf)*(10.**echvct(ptf))
            call flec2(bary,p2,ptf,1)  ! trace la fleche
          endif
        elseif(itrsdb(2,ptf).eq.deformee)then
          call draw3(drwdef(ptf))
          call ligh3(-1,-1,coult)
          call mov2to(pp(1,1),pp(2,1))
          do l=2,nbsom
            call lin2to(pp(1,l),pp(2,l))
          enddo
          call lin2to(pp(1,1),pp(2,1))
        endif

        if(itrsdb(3,ptf).eq.tenseur)then
          call ligh3(-1,-1,coult)
          call draw3(drwtsr(ptf))
          if(typag(3).eq.solu_som)then  ! solution aux sommets 
            do l=1,nbsom    ! trace des fleches du tenseur
              call tens2(ppi(1,l),solut3(1,p(l)),ptf)
            enddo
          elseif(typag(3).eq.solu_elm)then  ! solution aux elements
            call tens2(bary,solut3(1,nue),ptf) ! trace des fleches  du tenseur
          endif
        endif


        call ligh3(-1,-1,coult)
        call draw3(drwtra(ptf))
        if(qvoir(ptf).ne.pas_peau)then 
          if(itrsdb(2,ptf).ne.deformee)then
            do l=1,nbsom          ! trace le pourtour du triangle shrinke
              if(getbit(flg(nue),l).eq.oui)then
                ll=l+1
                if(ll.gt.nbsom)ll=1
                call mov2to(pp(1,l),pp(2,l))
                call lin2to(pp(1,ll),pp(2,ll))
              endif
            enddo
          else
            do l=1,nbsom            ! trace le pourtour du triangle initial
              if(getbit(flg(nue),l).eq.oui)then
                ll=l+1
                if(ll.gt.nbsom)ll=1
                if(voi(l,nue).le.0)then  ! arete frontiere avec l'exterieur ou  sous domaine differents
                  call thick(0.4)
                  call mov2to(ppi(1,l),ppi(2,l))
                  call lin2to(ppi(1,ll),ppi(2,ll))
                  call thick(0.01)
                else
                  call mov2to(ppi(1,l),ppi(2,l))
                  call lin2to(ppi(1,ll),ppi(2,ll))
                endif
              endif
            enddo
          endif
          do l=1,nbsom
            do k=1,dim    ! pour affichage des numeros aux points initiaux
              pp0(k,l)=ppi(k,l)
            enddo
          enddo
        elseif(qvoir(ptf).eq.pas_peau)then  ! affichage de la frontiere initiale
          do l=1,nbsom
            if(voi(l,nue).le.0)then  ! arete frontiere avec l'exterieur ou  sous domaine differents
              call thick(0.4)
              ll=l+1
              if(ll.gt.nbsom)ll=1
              call mov2to(ppi(1,l),ppi(2,l))
              call lin2to(ppi(1,ll),ppi(2,ll))
              call thick(0.01)
            endif
          enddo
        endif
         
200     continue
c              TRAITEMENT DE L'AFFICHAGE DES NUMEROS
        if(typtra(ptf).eq.references)then
c       =================================
c          if(typobj(pto).eq.'fonc')then
c            call instxt(outfil,'Pas de references pour les fonctions')
c            call afftxt(outfil)
c            goto 100
c          endif
          coul=coult
          call ctrtxt(0.5,0.5)
          call drw3tx(0.35,0.,0)
          k=2
          if(numtra(k,ptf).eq.noeuds.or.numtra(k,ptf).eq.tout)then
            do l=1,nbsom
              if(refs(p(l)).ne.0)then
                if(nbcolo.gt.8)then
                  coul=tciso(mod(mulcol*refs(p(l)),nbciso(ptf))+1,ptf)
                  if(coul.eq.colfnd)then
                    coul=coul+1
                  endif
                endif
                call ligh3(-1,-1,coul)
                call encod(dble(refs(p(l))),0.1D0,buf,lbuf)
                call txt2d(buf(1:lbuf),lbuf,pp0(1,l),pp0(2,l))
              elseif(typ(nue).eq.segment)then  ! refs =0 sur un segment --> affiche les points
                call drw3tx(0.3,0.,0)
                call txt2d('+',1,pp0(1,l),pp0(2,l))
                call drw3tx(0.35,0.,0)
              endif
            enddo
          endif
          if(numtra(k,ptf).eq.sous_dom.or.numtra(k,ptf).eq.tout
     +    .or.numtra(k,ptf).eq.faces)then
            if(refe(nue).ne.0)then
              if(nbcolo.gt.8)then
                coul=tciso(mod(mulcol*refe(nue),nbciso(ptf))+1,ptf)
                if(coul.eq.colfnd)then
                  coul=coul+1
                endif
              endif
              call ligh3(-1,-1,coul)
              call encod(dble(refe(nue)),0.1D0,buf,lbuf)
              call txt2d(buf(1:lbuf),lbuf,bary(1),bary(2))
            endif
          endif
          if(numtra(k,ptf).eq.aretes.or.numtra(k,ptf).eq.tout)then    ! ref des aretes 
            do l=1,3
              if(refff(l).ne.0)then
                if(nbcolo.gt.8)then
                  coul=tciso(mod(mulcol*refff(l),nbciso(ptf))+1,ptf)
                  if(coul.eq.colfnd)then
                    coul=coul+1
                  endif
                endif
                call ligh3(-1,-1,coul)
                call encod(dble(refff(l)),0.1D0,buf,lbuf)
                call txt2d(buf(1:lbuf),lbuf
     +                   ,0.5*(pp0(1,nusa(1,l))+pp0(1,nusa(2,l)))
     +                   ,0.5*(pp0(2,nusa(1,l))+pp0(2,nusa(2,l))) )
              endif
            enddo
          endif
          if(numtra(k,ptf).lt.0)then  ! abs(numtra(k,ptf)) : une reference particuliere
            do l=1,nbsom
              if(refs(p(l)).eq.abs(numtra(k,ptf)))then
                if(nbcolo.gt.8)then
                  coul=tciso(mod(mulcol*refs(p(l)),nbciso(ptf))+1,ptf)
                  if(coul.eq.colfnd)then
                    coul=coul+1
                  endif
                endif
                call ligh3(-1,-1,coul)
                call encod(dble(refs(p(l))),0.1D0,buf,lbuf)
                call txt2d(buf(1:lbuf),lbuf,pp0(1,l),pp0(2,l))
              endif
            enddo
            if(refe(nue).eq.abs(numtra(k,ptf)))then   ! ref de l'element 
              if(nbcolo.gt.8)then
                coul=tciso(mod(mulcol*refe(nue),nbciso(ptf))+1,ptf)
                if(coul.eq.colfnd)then
                  coul=coul+1
                endif
              endif
              call ligh3(-1,-1,coul)
              call encod(dble(refe(nue)),0.1D0,buf,lbuf)
              call txt2d(buf(1:lbuf),lbuf,bary(1),bary(2))
            endif
            do l=1,3                                        ! ref de l'arete 
              if(refff(l).eq.abs(numtra(k,ptf)))then
                if(nbcolo.gt.8)then
                  coul=tciso(mod(mulcol*refff(l),nbciso(ptf))+1,ptf)
                  if(coul.eq.colfnd)then
                    coul=coul+1
                  endif
                endif
                call ligh3(-1,-1,coul)
                call encod(dble(refff(l)),0.1D0,buf,lbuf)
                call txt2d(buf(1:lbuf),lbuf
     +                   ,0.5*(pp0(1,nusa(1,l))+pp0(1,nusa(2,l)))
     +                   ,0.5*(pp0(2,nusa(1,l))+pp0(2,nusa(2,l))) )
              endif
            enddo
          endif
        elseif(typtra(ptf).eq.numeros)then
c       ==================================
          call ctrtxt(0.5,0.5)
          call drw3tx(0.35,0.,0)
          call ligh3(-1,-1,coltxt)
          k=1
          if(numtra(k,ptf).eq.noeuds.or.numtra(k,ptf).eq.tout)then
            do l=1,nbsom                  ! numero des sommetss 
              if(num(p(l)).gt.0)then
                call encod(dble(num(p(l))),0.1D0,buf,lbuf)
                call txt2d(buf(1:lbuf),lbuf,pp0(1,l),pp0(2,l))
              endif
            enddo
          endif
          if(numtra(k,ptf).eq.sous_dom.or.numtra(k,ptf).eq.tout   ! numero des elements 
     +   .or.numtra(k,ptf).eq.faces)then
            if(nume(nue).gt.0)then
              call encod(dble(nume(nue)),0.1D0,buf,lbuf)
              call txt2d('['//buf(1:lbuf)//']',lbuf+2,bary(1),bary(2))
            endif
          endif
          if(numtra(k,ptf).eq.aretes.or.numtra(k,ptf).eq.tout)then  ! numero des aretes 
            call encod(dble(nue),0.1D0,buf,lbuf)
            call txt2d('('//buf(1:lbuf)//')',lbuf+2,bary(1),bary(2))
          endif
          if(numtra(k,ptf).lt.0)then !    abs(numtra(k,ptf)) 
            do l=1,nbsom
              if(num(p(l)).eq.abs(numtra(k,ptf)))then   ! numero de point
                call encod(dble(num(p(l))),0.1D0,buf,lbuf)
                call txt2d(buf(1:lbuf),lbuf,pp0(1,l),pp0(2,l))
              endif
            enddo
            if(nume(nue).eq.abs(numtra(k,ptf)))then     ! numero d'element
              call encod(dble(nume(nue)),0.1D0,buf,lbuf)
              call txt2d('['//buf(1:lbuf)//']',lbuf+2,bary(1),bary(2))
            endif
          endif
        endif
100     continue
      enddo
      end
