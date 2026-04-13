      subroutine aff_elm1(ptf,couper,nue,nuf,bary
     +   ,coord,som,voi,typ,refs,refe,reff,nume,num
     +   ,flg,solut1,solut2,solut3,nbcsol,typag,nbs,nbe,nbsol
     +   ,attv,prov,dim,aplcur,m,xm,ptoc)
c     affiche l'element  nue
      integer m(*)
      real xm(*)
      integer couper     !   elm_entier, elm_coupe, elm_section 
      integer nue,ptf,dim,ptoc
      integer prov              ! provenance de la facette: elm_entier | elm_section | elm_vol_iso | deformee 
      integer typag(3)          ! topologie | solu_elm | solu_som 
      integer nuf               ! numero de la face a voir ( cas d'un tetraedre) 
      integer nbsol(3)          !taille tableau de la solution 
      integer nbcsol(3),nbs,nbe,aplcur
      real coord(3,nbs)
      real solut1(1,*),solut2(3,*),solut3(9,*)
      integer som(4,nbe),voi(4,nbe),typ(nbe)
      integer refs(nbs),flg(nbe)
      integer nume(nbe),num(nbs)
      integer refe(nbe),reff(2,nbe)
      real bary(3)
      include'td2d.ins'
      integer attv(4,maxiso+maxbas+2)
      integer dicho,getbit
      external dicho,drwseg1,getbit
      external cangln,angfac
      real cangln,angfac
c ======================================================================
      real pp(3,4),ss(4)
      real pp0(3,4)
      real pp1(3,4)
      integer flgg,nufv,nuv,coul,coull,coult,coulf,refff(10)
      integer coultx
      integer im,k,l,ll,i1,i2,minis,maxis,lbuf,p(4),refa(4),pv(4)
      integer refft   !  numero de ref de face
      character*16 buf
      integer colfnd,coltxt,nbsom,nbp,base
      integer nusa(2,3) ! numero des 2 sommets de l'arete d'un triangle
      integer nusa4(2,4) ! numero des 2 sommets de l'arete d'un quadrangle
      integer nusf(3,4) ! numero des 3 sommets d'une face 
      integer nuaf(3,4) ! numero des 3 aretes d'une face 
      real co,rr,vv,bb
      logical bbool
      real x(4),y(4),z(4),vu(3),ptt(3)
      integer pl,pl1
      integer mulcol
      parameter(mulcol=17)   ! pour modulo des couleurs
      integer na,nr,fa,fr,pc,ps,o0,o1
      parameter(na=1,nr=2,fa=3,fr=4,pc=5,ps=6,o0=0,o1=-1)
      real ambience,diffuse,specul,hi_light,eps_co
      parameter(ambience=0.4)
      parameter(diffuse=0.7, eps_co=1.e-1)
      parameter(specul=0.7, hi_light=20.)
      data nusa/1,2 ,2,3 ,3,1/
      data nusa4/1,2 ,2,3 ,3,4 ,4,1/
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data nuaf/6,4,5 ,2,6,3 ,5,1,3 ,1,4,2/
       
      if(nue.le.0)then
c        print*,'AFF_ELM1: ERREUR nue <=0: ',nue
c        print*,'aff_elm1 ',' prov=',prov,' nue=',nue,' nuf=',nuf
c     +        ,' qvoir=',qvoir(ptf),' typag(1)=',typag(1)
c     +        ,' itrsdb(1,ptf)=',itrsdb(1,ptf)
c     +        ,' itrsdb(2,ptf)=',itrsdb(2,ptf)
c     +        ,' itrsdb(3,ptf)=',itrsdb(3,ptf)
        return
      endif
      if(couper.eq.elm_entier)then
        do l=1,maxref
          if(filtref(l,ptf).eq.fin) return ! fin de la liste des elements affichables
          if(filtref(l,ptf).eq.tous)       goto 222
          if(filtref(l,ptf).eq.refe(nue) ) goto 222
          if(typ(nue).eq.tetraedre)then
            call dc_reff(reff(1,nue),refff)   ! decodage des reff
            refft=refff(6+nuf)           ! numero de reference de la face nuf
            if(filtref(l,ptf).eq.refft ) goto 222 ! affiche la face du tetraedre
          endif
        enddo 
        return
      endif

222   continue
      refft=0
      if(affichage.eq.oui)call colbut(ptecran,colfnd,coltxt)
      flgg=flg(nue)
      call dc_reff(reff(1,nue),refff)   ! decodage des reff
      if(typ(nue).eq.tetraedre)then
        nbsom=3
        do l=1,nbsom      ! pour la face a voir: nuf 
          p(l)=som(nusf(l,nuf),nue)       ! numero des sommets de la face nuf 
          refa(l)=refff(nuaf(l,nuf))   ! numero de reference des aretes 
        enddo 
        refft=refff(6+nuf)           ! numero de reference de la face nuf
c        print*,'nue=',nue,' som=',(som(l,nue),l=1,4)
c        print*,'           refff=',(refff(l),l=1,10)
c        print*,'     nuf=',nuf,' p=',(p(l),l=1,3)
c        print*,'     refa=',(refa(l),l=1,4)
        nbsom=0
      elseif(typ(nue).eq.quadrangle)then
        nbsom=4
        do l=1,nbsom
          p(l)=som(l,nue)         ! numero des sommets 
          refa(l)=refff(l)     ! numero de reference des aretes 
        enddo
        refft=refe(nue)
      elseif(typ(nue).eq.triangle)then
        nbsom=3
        do l=1,nbsom
          p(l)=som(l,nue)         ! numero des sommets 
          refa(l)=refff(l)     ! numero de reference des aretes 
        enddo
        refft=refe(nue)
        do l=1,nbsom
cx          if(coplan(ptf).gt.0..and.prov.eq.elm_entier)then
          if(coplan(ptf).gt.0.)then
            if(voi(l,nue).gt.0)then  
              do k=1,3
                pv(k)=som(k,voi(l,nue)) ! sommets du voisin 
              enddo
              if(angfac(coord,nbs,p,pv).le.sin(coplan(ptf)*pi/180.))then
                call setbit(l,flgg,non)
              else
                call setbit(l,flgg,oui)
              endif
            endif
          endif
        enddo
      elseif(typ(nue).eq.segment)then
        nbsom=2
        do l=1,nbsom
          p(l)=som(l,nue)         ! numero des sommets 
          refa(l)=refff(l)     ! numero de reference des aretes 
        enddo
        refft=refe(nue)
      else
        print*,'AFF_ELM1: ERREUR typ(',nue,')= inconnu: ',typ(nue)
        call dring
        return
      endif
         
c     pp0 = coordonnees initiales
c     pp  = coordonnees shrinkees

      do l=1,nbsom
        do k=1,3
          pp0(k,l)=coord(k,p(l))  ! coordonnees non shrinkee 
        enddo
      enddo
      if(shrink(ptf).gt.0.)then
        do l=1,nbsom
          if(getbit(flg(nue),l).eq.oui)then
            ll=l-1
            if(ll.lt.1)ll=nbsom
            if(getbit(flg(nue),ll).eq.oui)then
             do k=1,3
              pp(k,l)=(1.-shrink(ptf))*pp0(k,l)+shrink(ptf)*bary(k)
             enddo
            else
              do k=1,3

                pp(k,l)=(1.-shrink(ptf))*pp0(k,l)
     +               +shrink(ptf)*(pp0(k,l)+pp0(k,ll))/2.
              enddo
            endif
          else
            ll=l+1
            if(ll.gt.nbsom)ll=1
            do k=1,3
              pp(k,l)=(1.-shrink(ptf))*pp0(k,l)
     +               +shrink(ptf)*(pp0(k,l)+pp0(k,ll))/2.
            enddo
          endif
        enddo
      else
        do l=1,nbsom
          do k=1,3
            pp(k,l)=pp0(k,l)
          enddo
        enddo
      endif
      if(stere)then
        call setcol(1.,1.,1.)
        call inqnco(coulf)
cx        call setcol(0.,0.,0.)
        call inqnco(coult)
        coultx=coult
      else
        coulf=colfac(ptf) ! couleur faces
        coult=coltrt(ptf) ! couleur traits
        coultx=coltxt
      endif
       
      goto(1,2,3,3,5),typ(nue)
1     continue
      call instxt(outfil,'AFF_ELM1:ERREUR: Type inconnu')               #FR
c     call instxt(outfil,'AFF_ELM1:ERROR: Unknown Type')                #GB
      call afftxt(outfil)
      print*,'type=',typ(nue),' nue=',nue,' typag=',typag,' prov=',prov
      call dring
      return

2     continue  !segment
c     ===================
        if(affichage.eq.proximite.or.affichage.eq.designation)then
          return
        endif
        call thick(0.7)
        if(nbcolo.gt.8)then   
          if(stere)then
            rr=1.
            vv=1.
            bb=1.
            call setcol(rr,vv,bb)
            call inqnco(coul)  
          else
            k=mod(ptoc+1,nbbase(ptf))+1
            rr=colbas(1,k,ptf)
            vv=colbas(2,k,ptf)
            bb=colbas(3,k,ptf)
            call setcol(rr, vv, bb)
            call inqnco(coul)
            if(coul.eq.colfnd)then
              coul=coul+1
            endif
          endif
        else
          coul=coult
        endif
        call ligh3(-1,-1,coul)
        call mov3to(pp(1,1),pp(2,1),pp(3,1))
        call lin3to(pp(1,2),pp(2,2),pp(3,2))
        call thick(0.01)
      goto 100
       
3     continue !triangle et quadrangle
c     ================================
        if(affichage.eq.proximite.or.affichage.eq.designation)then
c          print*,'intersection du triangle avec les trois  1/2 droites'
          do l=1,3
           call intertri(pp0,stkxyz(1,2*l-1),stkxyz(1,mxsktx-l+1),bbool)
            if(bbool)then
              text(l:l)='O'
c              if(nue.gt.0)then
c                print*,'aff_elm1:intertri OK avec nue=',nue,' nuf=',nuf
c              endif
            endif
          enddo
          return
        endif

c        print*,'aff_elm1 ',' prov=',prov,' nue=',nue,' nuf=',nuf
c     +        ,' qvoir=',qvoir(ptf),' typag(1)=',typag(1)
c     +        ,' itrsdb(1,ptf)=',itrsdb(1,ptf)
c     +        ,' itrsdb(2,ptf)=',itrsdb(2,ptf)
c     +        ,' itrsdb(3,ptf)=',itrsdb(3,ptf)
        if(prov.eq.elm_vol_iso)then  ! surface iso : solut1 sur l'element
             k=dicho(tviso(1,ptf),nbciso(ptf),solut1(1,nue))
             if(nbcolo.gt.8)then   ! couleur remplissage de la facette
               if(stere)then
                 rr=1.
                 vv=1.
                 bb=1.
               else
                 call ligh3(-1,-1,tciso(k,ptf))
                 call inqcol(rr,vv,bb)
               endif
              co=max(eps_co,cangln(pp0,ptf)) ! prdscl entre normale et observateur 
              rr=min(ambience+diffuse*co*rr+specul*co**hi_light,1.)
              vv=min(ambience+diffuse*co*vv+specul*co**hi_light,1.)
              bb=min(ambience+diffuse*co*bb+specul*co**hi_light,1.)
c               co=cangln(pp0,ptf) ! prdscl entre normale et observateur 
c               rr= ambience+(1.-ambience)*co*rr
c               vv= ambience+(1.-ambience)*co*vv
c               bb= ambience+(1.-ambience)*co*bb
               call setcol(rr,vv,bb) ! degrade sur la couleur
               call inqnco(coul)
             else
               coul=colfnd
             endif
             do l=1,nbsom
               x(l)=pp0(1,l)
               y(l)=pp0(2,l)
               z(l)=pp0(3,l)
             enddo
             call draw3(drwtra(ptf))
             call poly3f(x,y,z,nbsom,coul,coult,2)  ! trace facette et contour
cx             call draw3(drwiso(ptf))
        elseif(prov.eq.deformee)then   ! deformees
c             print*,'aff_elm1 deforme nue=',nue,' nuf=',nuf
c     +       ,' cofdef=',cofdef(ptf),' echdef=',echdef(ptf)
c     +       ,' nuf=',nuf
c            coordonnees deformees
             call draw3(drwdef(ptf))
             do l=1,nbsom
               if(couper.ne.elm_entier)then
cx               if(typ(nue).eq.tetraedre.and.nuf.eq.0 )then ! si  coupe:  pp1= coord initiales
                 pp1(1,l)=pp0(1,l)
                 pp1(2,l)=pp0(2,l)
                 pp1(3,l)=pp0(3,l)
               else            ! si pas coupe:  pp1= coord deformees
                 pp1(1,l)=pp0(1,l)
     +                  +solut2(1,p(l))*cofdef(ptf)*(10.**echdef(ptf))
                 pp1(2,l)=pp0(2,l)
     +                  +solut2(2,p(l))*cofdef(ptf)*(10.**echdef(ptf))
                 pp1(3,l)=pp0(3,l)
     +                  +solut2(3,p(l))*cofdef(ptf)*(10.**echdef(ptf))
               endif
               x(l)=pp1(1,l)
               y(l)=pp1(2,l)
               z(l)=pp1(3,l)
             enddo
             if(itrsdb(1,ptf).eq.isovaleurs)then
               if(typag(1).eq.solu_som)then  ! solution scalaire aux sommets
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
c                  trace des iso au trait
                   call poly3f(x,y,z,nbsom,colfnd,coult,0)  ! trace facette seule a la couleur du fond
                   call tisop1(pp1,ss,3,nbsom,tviso(1,ptf)
     +             ,attv,minis,maxis,drwseg1)
                   call draw3(drwtra(ptf))
                 else ! iso remplissage
                   call pois3d(pp1,ss,3,nbsom,tviso(1,ptf)
     +             ,minis,maxis,tciso(1,ptf))
                 endif
               elseif(typag(1).eq.solu_elm)then  ! solution scalaire sur element
                 k=dicho(tviso(1,ptf),nbciso(ptf),solut1(1,nue))
                 if(nbcolo.gt.8)then   ! couleur remplissage de la facette
                   call ligh3(-1,-1,tciso(k,ptf))
                   call inqcol(rr,vv,bb)
                   if(stere)then
                     rr=max(rr,vv,bb)
                     vv=rr
                     bb=rr
                   endif
                 else
                   call ligh3(-1,-1,colfnd)
                   call inqcol(rr,vv,bb)
                 endif
              co=max(eps_co,cangln(pp1,ptf)) ! prdscl entre normale et observateur 
              rr=min(ambience+diffuse*co*rr+specul*co**hi_light,1.)
              vv=min(ambience+diffuse*co*vv+specul*co**hi_light,1.)
              bb=min(ambience+diffuse*co*bb+specul*co**hi_light,1.)
c               co=cangln(pp1,ptf) ! prdscl entre normale et observateur 
c               rr= ambience+(1.-ambience)*co*rr
c               vv= ambience+(1.-ambience)*co*vv
c               bb= ambience+(1.-ambience)*co*bb
                 call setcol(rr,vv,bb) ! degrade sur la couleur
                 call inqnco(coul)
                 call poly3f(x,y,z,nbsom,coul,coult,0) ! trace facette seule
                 call finfac
cx                 call draw3(drwtra(ptf))
               endif
             else
               if(nbcolo.gt.8)then     ! couleur remplissage de la facette
                 if(stere)then
                   rr=1.
                   vv=1.
                   bb=1.
                 else
                   call ligh3(-1,-1,coulf)
                   call inqcol(rr,vv,bb)
                 endif
                 co=max(eps_co,cangln(pp1,ptf)) ! prdscl entre normale et observateur 
                 rr=min(ambience+diffuse*co*rr+specul*co**hi_light,1.)
                 vv=min(ambience+diffuse*co*vv+specul*co**hi_light,1.)
                 bb=min(ambience+diffuse*co*bb+specul*co**hi_light,1.)
c                 co=cangln(pp1,ptf) ! prdscl entre normale et observateur 
c                 rr= ambience+(1.-ambience)*co*rr
c                 vv= ambience+(1.-ambience)*co*vv
c                 bb= ambience+(1.-ambience)*co*bb
                 call setcol(rr,vv,bb) ! degrade sur la couleur
                 call inqnco(coul)
               else
                 coul=colfnd
               endif
               if(drwdef(ptf) .eq. transparent)then
                 call draw3(0)
                 call poly3f(x,y,z,nbsom,coul,coult,1)  ! trace contour
               else
                 call poly3f(x,y,z,nbsom,coul,coult,0)  ! trace facette et contour
               endif
             endif
        elseif(itrsdb(1,ptf).eq.isovaleurs
     +  .and.itrsdb(2,ptf).ne.deformee)then ! pour ne pas trace d'iso sur l'objet
c             print*,'aff_elm1 isoval nue=',nue,' nuf=',nuf,' prov=',prov
c     +             ,' qvoir=',qvoir(ptf),' typag(1)=',typag(1)
c     +             ,' sviso=',sviso(ptf)
cx             call draw3(drwtra(ptf))
cy             call draw3(drwiso(ptf))
cy             if(sviso(ptf).eq.volumes_iso)then  ! topologie
cy               if(qvoir(ptf).eq.faces_vues
cy     +         .or.qvoir(ptf).eq.faces_cachees)then
cy                 if(nbcolo.gt.8)then   ! couleur dependante de l'objet (ptoc)
cy                    if(typtra(ptf).ne.references
cy     +              .or.numtra(2,ptf).ne.sous_dom)then
cy                      if(refe(nue).gt.0)then
cy                         if(nbciso(ptf).le.0)then
cy                           call ligh3(-1,-1,colfnd)
cy                         else
cy                           call ligh3(-1,-1,
cy     +                   tciso(mod(mulcol*refe(nue),nbciso(ptf))+1,ptf))
cy                         endif
cy                      endif
cy                    else
cycx                      call ligh3(-1,-1,
cycx     +                   tciso(mod(ptoc,nbciso(ptf))+1,ptf))
cy                      k=mod(ptoc,nbbase(ptf))
cy                      call setcol(colbas(1,k,ptf),colbas(2,k,ptf)
cy     +                      ,colbas(3,k,ptf))
cy                    endif
cy                    call inqcol(rr,vv,bb)
cy                    co=max(eps_co,cangln(pp0,ptf)) ! prdscl entre normale et observateur 
cy                    rr=min(max(ambience,co*rr+co**hi_light),1.)
cy                    vv=min(max(ambience,co*vv+co**hi_light),1.)
cy                    bb=min(max(ambience,co*bb+co**hi_light),1.)
cy                    call setcol(rr,vv,bb) ! degrade sur le cyan pur
cy                    call inqnco(coul)
cy                 else       ! couleur remplissage de la facette
cy                   coul=colfnd
cy                 endif
cy                 do l=1,nbsom
cy                   x(l)=pp(1,l)
cy                   y(l)=pp(2,l)
cy                   z(l)=pp(3,l)
cy                 enddo
cycx                 call poly3f(x,y,z,nbsom,coul,coult,2)  ! facette remplie avec contour
cy                 call poly3f(x,y,z,nbsom,coul,coult,0)  ! facette remplie
cy               elseif(prov.eq.elm_section)then
cyc                   call ligh3(-1,-1,colfnd) ! on rempli le triangle a la couleur du fond
cy                   do l=1,nbsom
cy                     x(l)=pp(1,l)
cy                     y(l)=pp(2,l)
cy                     z(l)=pp(3,l)
cy                   enddo
cycx                   if(prov.eq.elm_section.and.coplan(ptf).ne.0.)then
cy                     call poly3f(x,y,z,nbsom,coulf,coult,0) ! facette seule
cycx                   else
cycx                     call poly3f(x,y,z,nbsom,coulf,coult,2) ! facette et contour
cycx                   endif
cycxcx                   call draw3(drwtra(ptf))
cy               endif
cy             endif
cxxxxx             if(   qvoir(ptf).ne.pas_peau .or.
cx             if( .true. .or.
cx     +          (cutbd(ptf).eq.coupe.and.modcut(ptf).ne.section_cut)
cx     +         .or.prov.eq.elm_section
cx     +       )then   
c              TRACE LES ISOVALEURS
               call draw3(drwiso(ptf))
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
c                  trace des iso au trait
                   do l=1,nbsom
                     x(l)=pp(1,l)
                     y(l)=pp(2,l)
                     z(l)=pp(3,l)
                   enddo
                   if(qvoir(ptf).ne.peau_traits)then
                     call poly3f(x,y,z,nbsom,colfnd,coult,0) ! rempli la facette a la couleur du fond
                   endif
                   call tisop1(pp,ss,3,nbsom,tviso(1,ptf)
     +             ,attv,minis,maxis,drwseg1)  
                   call draw3(drwtra(ptf))
                 else ! iso remplissage
                   call pois3d(pp,ss,3,nbsom,tviso(1,ptf)
     +             ,minis,maxis,tciso(1,ptf))
                 endif
               elseif(typag(1).eq.solu_elm)then  ! solution par element
                 k=dicho(tviso(1,ptf),nbciso(ptf),solut1(1,nue))
                 if(nbcolo.gt.8)then    ! couleur remplissage de la facette
                   coul=tciso(k,ptf)
                 else
                   coul=colfnd
                 endif
                 do l=1,nbsom
                   x(l)=pp(1,l)
                   y(l)=pp(2,l)
                   z(l)=pp(3,l)
                 enddo
cx                 if(qvoir(ptf).eq.pas_peau
cx     +              .and.modcut(ptf).eq.section_cut
cx     +              .and.prov.eq.elm_section
cx     +              .and.nbcolo.le.8
cx     +           )then
cx                   call poly3f(x,y,z,nbsom,coul,coult,2)  ! remplie la facette + contour
cx                 else
                   call poly3f(x,y,z,nbsom,coul,coult,0)  ! remplie la facette
cx                 endif
               endif
cx             endif
cx             call draw3(drwtra(ptf))
        elseif(typag(1).eq.topologie)then    ! surface seule
c          print*,'aff_elm1  topologie qvoir=',qvoir(ptf)
          call draw3(drwtra(ptf))
          if(qvoir(ptf).eq.faces_vues.or.qvoir(ptf).eq.faces_cachees
     +    )then
            if(nbcolo.gt.8)then   ! couleur remplissage de la facette
               if(stere)then
                 rr=1.
                 vv=1.
                 bb=1.
               else  ! couleur dependante de l'objet (ptoc)
cx                 call ligh3(-1,-1,
cx     +                   tciso(mod(ptoc,nbciso(ptf))+1,ptf))
                 k=mod(ptoc,nbbase(ptf))+1
                 rr=colbas(1,k,ptf)
                 vv=colbas(2,k,ptf)
                 bb=colbas(3,k,ptf)
                 call setcol(rr, vv, bb)
                 call inqcol(rr,vv,bb)
c                 call ligh3(-1,-1,coulf)
c                 call inqcol(rr,vv,bb)
               endif
cx               if(typtra(ptf).ne.references.or.numtra(2,ptf).ne.sous_dom
cx     +         )then
cx                 if(refe(nue).gt.0)then
cx                   if(nbciso(ptf).le.1)then
cx                     call ligh3(-1,-1,colfnd)
cx                   else
cx                     call ligh3(-1,-1,
cx     +                   tciso(mod(mulcol*refe(nue),nbciso(ptf))+1,ptf))
cx                   endif
cx                   call inqcol(rr,vv,bb)
cx                 endif
cx               endif
              co=max(eps_co,cangln(pp0,ptf)) ! prdscl entre normale et observateur 
              rr=min(ambience+diffuse*co*rr+specul*co**hi_light,1.)
              vv=min(ambience+diffuse*co*vv+specul*co**hi_light,1.)
              bb=min(ambience+diffuse*co*bb+specul*co**hi_light,1.)
c               co=cangln(pp0,ptf) ! prdscl entre normale et observateur 
c               rr= ambience+(1.-ambience)*co*rr
c               vv= ambience+(1.-ambience)*co*vv
c               bb= ambience+(1.-ambience)*co*bb
               call setcol(rr,vv,bb) ! degrade sur la couleur
               call inqnco(coul)
            else
              coul=colfnd
            endif
            do l=1,nbsom
              x(l)=pp(1,l)
              y(l)=pp(2,l)
              z(l)=pp(3,l)
            enddo
            call poly3f(x,y,z,nbsom,coul,coult,0)  ! facette remplie sans contour
          elseif(prov.eq.elm_section)then
c              call ligh3(-1,-1,colfnd) ! on rempli le triangle a la couleur du fond
              do l=1,nbsom
                x(l)=pp(1,l)
                y(l)=pp(2,l)
                z(l)=pp(3,l)
              enddo
c              if(coplan(ptf).ne.0.)then
c                call poly3f(x,y,z,nbsom,colfnd,coult,0) ! facette  seule  a la couleur du fond
c              else
                call poly3f(x,y,z,nbsom,colfnd,coult,2) ! facette a la couleur du fond et contour
c              endif
cx              call draw3(drwtra(ptf))
          endif
        endif
       

        if(itrsdb(2,ptf).eq.vecteur)then  
c            print*,'aff_elm1 vecteur nue=',nue,' nuf=',nuf,' prov=',prov
c     +             ,' qvoir=',qvoir(ptf),' aplcur=',aplcur
             call draw3(drwvct(ptf))
             if(typag(2).eq.solu_som)then
               do l=1,nbsom    ! trace des fleches aux sommets du triangle
                call draw_fleche(typvct(ptf)
     +            ,cofvct(ptf)*(10.**echvct(ptf))
     +            ,pp0(1,l),solut2(1,p(l)),nbcsol(2),outfil,coulf,coult)
               enddo
               if(stere)then
                 call setcol(1.,1.,1.) 
               else
                 call setcol(1.,0.5,0.5)   ! rouge
               endif
               call inqnco(coull)
               call draw3(drwtra(ptf))
cx               call ligh3(-1,-1,coull)
               pl=aplcur
33             continue
               if(pl.gt.0)then  ! si points caracteristiques ou lignes de courant
                 if(m(pl+1).lt.0)then    ! ligne de courant
c                   print*,'  m(aplcur)=',m(pl)        ! next
c                   print*,'  m(aplcur+1)=',m(pl+1)    ! type <0
c                   print*,'  m(aplcur+2)=',m(pl+2)    ! sens  pour fleche
c                   print*,'  m(aplcur+3)=',m(pl+3)    ! flag fleche
c                   print*,'  m(aplcur+4)=',m(pl+4)    ! nb points
c                   print*,'  pl=',pl
                   nbp=m(pl+4)   !  nombre de points
                   base=pl+5     ! premiere coordonnee
                   if(m(pl+3).ne.0 .and. nbp.gt.3)then   ! si on doit tracer une fleche
                     im=base+3*(nbp/2)    ! milieu
                     if(m(pl+2).gt.0)then   !  sens   pour tracer une fleche...
                       do k=1,3
                         ptt(k)=xm(im+k-1)
                         vu(k) =coflgv(ptf)*(10.**echlgv(ptf))
     +                                     *(xm(im+3+k-1)-ptt(k))
                       enddo
                     else
                       do k=1,3
                         ptt(k)=xm(im+k-1)
                         vu(k) =coflgv(ptf)*(10.**echlgv(ptf))
     +                                     *(ptt(k)-xm(im+3+k-1))
                       enddo
                     endif
                     call flec3(ptt(1),ptt(2),ptt(3),vu(1),vu(2),vu(3),
     +                   4,coull,coull)
                   endif
                   k=base
                   call mov3to(xm(k),xm(k+1),xm(k+2))
                   k=k+3
                   do l =2,nbp
                     call lin3to(xm(k),xm(k+1),xm(k+2))
                     k=k+3
                   enddo
                 elseif(m(pl+1).eq.o0)then    ! pas point caracteristique
                 elseif(m(pl+1).eq.fr)then
                   call txt3d('Fr',2,xm(pl+2),xm(pl+3),xm(pl+4))
                 elseif(m(pl+1).eq.fa)then
                   call txt3d('Fa',2,xm(pl+2),xm(pl+3),xm(pl+4))
                 elseif(m(pl+1).eq.pc)then
                   call txt3d('PC',2,xm(pl+2),xm(pl+3),xm(pl+4))
                 elseif(m(pl+1).eq.nr)then
                   call txt3d('Nr',2,xm(pl+2),xm(pl+3),xm(pl+4))
                 elseif(m(pl+1).eq.na)then
                   call txt3d('Na',2,xm(pl+2),xm(pl+3),xm(pl+4))
                 elseif(m(pl+1).eq.ps)then
                   call txt3d('PS',2,xm(pl+2),xm(pl+3),xm(pl+4))
                 elseif(m(pl+1).eq.o1)then
                   call txt3d('??',2,xm(pl+2),xm(pl+3),xm(pl+4))
                 endif
                 pl1=m(pl)
c                destruction du bloc
                 call aldydl(m,pl)
                 pl=pl1
                 goto 33
               endif
             elseif(typag(2).eq.solu_elm)then
c              trace la fleche au barycentre
               call draw_fleche(typvct(ptf)
     +        ,cofvct(ptf)*(10.**echvct(ptf))
     +       ,bary,solut2(1,p(1)),nbcsol(2),outfil,coulf,coult)
cx               call draw3(drwtra(ptf))
             endif
        endif

        if(itrsdb(3,ptf).eq.tenseur)then  
c          print*,'aff_elm1 tenseur nue=',nue,' nuf=',nuf,' prov=',prov
c     +           ,' qvoir=',qvoir(ptf),' aplcur=',aplcur
           call draw3(drwtsr(ptf))
           if(typag(3).eq.solu_som)then
             do l=1,nbsom    ! trace des tenseurs aux sommets du triangle
               call tens3(pp0(1,l),solut3(1,p(l)),ptf,coulf,coult)
             enddo
           elseif(typag(3).eq.solu_elm)then
c            trace le tenseur au barycentre
             call tens3(bary,solut3(1,p(1)),ptf,coulf,coult)
           endif
        endif


        if(qvoir(ptf).ne.pas_peau.or.prov.eq.deformee)then
c          print*,'aff_elm1 last trace nue=',nue,' nuf=',nuf
c     +          ,' prov=',prov,' qvoir=',qvoir(ptf)
c     +          ,' typag(1)=',typag(1)
          if(prov.eq.deformee)then
            call draw3(drwdef(ptf))
          else
            call draw3(drwtra(ptf))
          endif
          if(  itrsdb(1,ptf).eq.isovaleurs
     +    .and.itrsdb(2,ptf).eq.deformee
     +    .and.qvoir(ptf).ne.peau_traits
     +    .and.qvoir(ptf).ne.pas_peau
     +    .and.prov.ne.deformee)then  ! remplissage de la face
             do l=1,nbsom
               x(l)=pp(1,l)
               y(l)=pp(2,l)
               z(l)=pp(3,l)
             enddo
             if(nbcolo.gt.8)then    ! couleur remplissage de la facette
               if(stere)then
                 rr=1.
                 vv=1.
                 bb=1.
               else  ! couleur dependante de l'objet (ptoc)
cx                 call ligh3(-1,-1,
cx     +                   tciso(mod(ptoc,nbciso(ptf))+1,ptf))
                 k=mod(ptoc,nbbase(ptf))+1
                 rr=colbas(1,k,ptf)
                 vv=colbas(2,k,ptf)
                 bb=colbas(3,k,ptf)
                 call setcol(rr, vv, bb)
                 call inqcol(rr,vv,bb)
               endif
              co=max(eps_co,cangln(pp0,ptf)) ! prdscl entre normale et observateur 
              rr=min(ambience+diffuse*co*rr+specul*co**hi_light,1.)
              vv=min(ambience+diffuse*co*vv+specul*co**hi_light,1.)
              bb=min(ambience+diffuse*co*bb+specul*co**hi_light,1.)
c               co=cangln(pp0,ptf) ! prdscl entre normale et observateur 
c               rr= ambience+(1.-ambience)*co*rr
c               vv= ambience+(1.-ambience)*co*vv
c               bb= ambience+(1.-ambience)*co*bb
               call setcol(rr,vv,bb) 
               call inqnco(coul)
             else
               coul=colfnd
             endif
             call poly3f(x,y,z,nbsom,coul,coult,0) ! facette remplie sans contour
          else
              do l=1,nbsom ! trace les aretes 
                if(getbit(flgg,l).eq.oui)then
                  if(nbsom.eq.3)then
                    i1=nusa(1,l)
                    i2=nusa(2,l)
                  else
                    i1=nusa4(1,l)
                    i2=nusa4(2,l)
                  endif
                  coul=coult
                  if(refa(l).gt.0.and.nbcolo.gt.8)then
                    if(nbciso(ptf).gt.1)then
                      coul=tciso(mod(mulcol*refa(l),nbciso(ptf))+1,ptf)
                      if(coul.eq.colfnd)then
                        coul=coul+1
                      endif
                    endif
                  endif
                  if(stere)then
                    rr=1.
                    vv=1.
                    bb=1.
                    call setcol(rr,vv,bb) 
                    call inqnco(coul)
                  else
                    coul=coult
                  endif
                  call ligh3(-1,-1,coul)
                  if(prov.eq.deformee)then
                    call mov3to(pp1(1,i1),pp1(2,i1),pp1(3,i1))
                    call lin3to(pp1(1,i2),pp1(2,i2),pp1(3,i2))
                  elseif(prov.ne.elm_section.or.coplan(ptf).eq.0.)then
                    call mov3to(pp(1,i1),pp(2,i1),pp(3,i1))
                    call lin3to(pp(1,i2),pp(2,i2),pp(3,i2))
                  endif
                endif
              enddo
          endif
        elseif(   qvoir(ptf).eq.pas_peau 
     +       .and. prov.ne.elm_section
     +       .and.typ(nue).eq.triangle )then ! trace des OBJETS 
          k=0
          do l=1,nbsom 
            if(voi(l,nue).le.0)then   
              k=k+1
            endif
          enddo
          if(k.ne.nbsom)then  ! pas tous les voisins nuls
            call draw3(drwtra(ptf))
            call thick(1.)
            if(stere)then
              rr=1.
              vv=1.
              bb=1.
              call setcol(rr,vv,bb) 
              call inqnco(coul)
            else
              coul=coult
            endif
            call ligh3(-1,-1,coul)
            do l=1,nbsom ! trace les aretes 
              if(voi(l,nue).le.0)then  
                i1=nusa(1,l)
                i2=nusa(2,l)
                call mov3to(pp(1,i1),pp(2,i1),pp(3,i1))
                call lin3to(pp(1,i2),pp(2,i2),pp(3,i2))
              endif
            enddo
            call thick(0.01)
          endif
        endif
        goto 100


5     continue !tetraedre
c     ====================
        nbsom=3
        flgg=-1     ! trace les 3 cotes 
        do l=1,nbsom
          p(l)=som(nusf(l,nuf),nue)
          do k=1,3
            pp0(k,l)=coord(k,p(l))
          enddo
        enddo
        if(shrink(ptf).gt.0.)then
          do l=1,nbsom ! les 3 sommets de la face nuf 
            do k=1,3
              pp(k,l)=(1.-shrink(ptf))*coord(k,p(l))
     +                     +shrink(ptf)*bary(k)
            enddo
          enddo
        else
          do l=1,nbsom
            do k=1,3
              pp(k,l)=coord(k,p(l))
            enddo
          enddo
        endif
        do l=1,nbsom
          if(coplan(ptf).gt.0.)then
            call vois_peau(nue,nuf,l,nuv,nufv,som,voi,nbe)   ! le voisin sur la peau de nue par l'arete l 
            if(nuv.gt.0)then  ! si ce voisin existe 
              do k=1,3
                pv(k)=som(nusf(k,nufv),nuv)
              enddo
              if(angfac(coord,nbs,p,pv).le.sin(coplan(ptf)*pi/180.))then
                call setbit(l,flgg,non)
              else
                call setbit(l,flgg,oui)
              endif
            endif
          endif
        enddo
      goto 3 ! on traite la face comme un triangle 
  
c              TRAITEMENT DE L'AFFICHAGE DES NUMEROS
100   continue
c     numeros
      if(couper.ne.elm_entier)then
        return
      endif
      if(typtra(ptf).eq.references)then
c     =================================
        call ctrtxt(0.5,0.5)
        call drw3tx(0.35,0.,0)
        call ligh3(-1,-1,coultx)
        k=2
        if(numtra(k,ptf).eq.noeuds.or.numtra(k,ptf).eq.tout)then
          do l=1,nbsom
            if(refs(p(l)).ne.0)then
              coul=coultx 
              if(nbcolo.gt.8)then
                if(nbciso(ptf).gt.1)then
                  coul=tciso(mod(mulcol*refs(p(l)),nbciso(ptf))+1,ptf)
                  if(coul.eq.colfnd)then
                    coul=coul+1
                  endif
                  call ligh3(-1,-1,coul)
                endif
              endif
              call encod(dble(refs(p(l))),1.D0,buf,lbuf)
              call txt3d(buf(1:lbuf),lbuf,pp0(1,l),pp0(2,l),pp0(3,l))
            elseif(typ(nue).eq.segment)then  ! refs =0 sur un segment --> affiche les points
              call drw3tx(0.3,0.,0)
              call txt3d('+',1,pp0(1,l),pp0(2,l),pp0(3,l))
              call drw3tx(0.35,0.,0)
            endif
          enddo
        endif
c        if(numtra(k,ptf).eq.sous_dom.or.numtra(k,ptf).eq.tout)then   ! ref des elements 
        if(numtra(k,ptf).eq.sous_dom)then   ! ref des elements 
          if(refe(nue).ne.0)then
            if(nbcolo.gt.8)then
              if(nbciso(ptf).gt.1)then
                coul=tciso(mod(mulcol*refe(nue),nbciso(ptf))+1,ptf)
                if(coul.eq.colfnd)then
                  coul=coul+1
                endif
                call ligh3(-1,-1,coul)
              endif
            endif
            call encod(dble(refe(nue)),1.D0,buf,lbuf)
            call txt3d(buf(1:lbuf),lbuf,bary(1),bary(2),bary(3))
          endif
        endif
        if(numtra(k,ptf).eq.faces.or.numtra(k,ptf).eq.tout)then   ! ref des faces
          if(refft.ne.0)then
            if(nbcolo.gt.8)then
              if(nbciso(ptf).gt.1)then
                coul=tciso(mod(mulcol*refft,nbciso(ptf))+1,ptf)
                if(coul.eq.colfnd)then
                  coul=coul+1
                endif
                call ligh3(-1,-1,coul)
              endif
            endif
            call encod(dble(refft),1.D0,buf,lbuf)
            call txt3d(buf(1:lbuf),lbuf,bary(1),bary(2),bary(3))
          endif
        endif
        if(numtra(k,ptf).eq.aretes.or.numtra(k,ptf).eq.tout)then    ! ref des aretes 
          do l=1,3  ! les 3 aretes du triangle 
            if(refa(l).gt.0)then
c              print*,'arete',som(nusa(1,l),nue),som(nusa(2,l),nue)
c     +             , ' refa=',refa(l)
              coul=coultx
              if(nbcolo.gt.8)then
                if(nbciso(ptf).gt.1)then
                  coul=tciso(mod(mulcol*refa(l),nbciso(ptf))+1,ptf)
                  if(coul.eq.colfnd)then
                    coul=coul+1
                  endif
                endif
              endif
              call ligh3(-1,-1,coul)
              call encod(dble(refa(l)),1.D0,buf,lbuf)
              if(typ(nue).eq.2)then ! segment
                call txt3d(buf(1:lbuf),lbuf
     +                   ,0.5*(pp0(1,1)+pp0(1,2))
     +                   ,0.5*(pp0(2,1)+pp0(2,2))
     +                   ,0.5*(pp0(3,1)+pp0(3,2)) )
              else
                call txt3d(buf(1:lbuf),lbuf
     +                   ,0.5*(pp0(1,nusa(1,l))+pp0(1,nusa(2,l)))
     +                   ,0.5*(pp0(2,nusa(1,l))+pp0(2,nusa(2,l)))
     +                   ,0.5*(pp0(3,nusa(1,l))+pp0(3,nusa(2,l))) )
              endif
            endif
          enddo
        endif
        if(numtra(k,ptf).lt.0)then ! abs(numtra(k,ptf)) : une reference particuliere
          do l=1,nbsom
            if(refs(p(l)).eq.abs(numtra(k,ptf)))then
              coul=coultx
              if(nbcolo.gt.8)then
                if(nbciso(ptf).gt.1)then
                  coul=tciso(mod(mulcol*refs(p(l)),nbciso(ptf))+1,ptf)
                  if(coul.eq.colfnd)then
                    coul=coul+1
                  endif
                endif
              endif
              call ligh3(-1,-1,coul)
              call encod(dble(refs(p(l))),1.D0,buf,lbuf)
              call txt3d(buf(1:lbuf),lbuf,pp0(1,l),pp0(2,l),pp0(3,l))
            endif
          enddo
          if(refe(nue).eq.abs(numtra(k,ptf)))then  ! ref de l'element 
            coul=coultx
            if(nbcolo.gt.8)then
              if(nbciso(ptf).gt.1)then
                coul=tciso(mod(mulcol*refe(nue),nbciso(ptf))+1,ptf)
              endif
            endif
            call ligh3(-1,-1,coul)
            call encod(dble(refe(nue)),1.D0,buf,lbuf)
            call txt3d(buf(1:lbuf),lbuf,bary(1),bary(2),bary(3))
          endif
          if(typ(nue).eq.tetraedre)then
            if(refft.eq.abs(numtra(k,ptf)))then  ! ref de la face  de l'element 
              coul=coultx
              if(nbcolo.gt.8)then
                if(nbciso(ptf).gt.1)then
                  coul=tciso(mod(mulcol*refft,nbciso(ptf))+1,ptf)
                  if(coul.eq.colfnd)then
                    coul=coul+1
                  endif
                endif
              endif
              call ligh3(-1,-1,coul)
              call encod(dble(refft),1.D0,buf,lbuf)
              call txt3d(buf(1:lbuf),lbuf,bary(1),bary(2),bary(3))
            endif
          endif
          do l=1,3                                        ! ref de l'arete 
            if(refa(l).eq.abs(numtra(k,ptf)))then
              coul=coultx
              if(nbcolo.gt.8)then
                if(nbciso(ptf).gt.1)then
                  coul=tciso(mod(mulcol*refa(l),nbciso(ptf))+1,ptf)
                  if(coul.eq.colfnd)then
                    coul=coul+1
                  endif
                endif
              endif
              call ligh3(-1,-1,coul)
              call encod(dble(refa(l)),1.D0,buf,lbuf)
              call txt3d(buf(1:lbuf),lbuf
     +                 ,0.5*(pp0(1,nusa(1,l))+pp0(1,nusa(2,l)))
     +                 ,0.5*(pp0(2,nusa(1,l))+pp0(2,nusa(2,l)))
     +                 ,0.5*(pp0(3,nusa(1,l))+pp0(3,nusa(2,l))) )
            endif
          enddo
        endif
      elseif(typtra(ptf).eq.numeros)then
c     ==================================
        call ctrtxt(0.5,0.5)
        call drw3tx(0.35,0.,0)
        call ligh3(-1,-1,coultx)
        k=1
        if(numtra(k,ptf).eq.noeuds.or.numtra(k,ptf).eq.tout)then
          do l=1,nbsom                                            ! numero des sommetss 
            if(num(p(l)).gt.0)then
              call encod(dble(num(p(l))),1.D0,buf,lbuf)
              call txt3d(buf(1:lbuf),lbuf,pp0(1,l),pp0(2,l),pp0(3,l))
            endif
          enddo
        endif
        if(numtra(k,ptf).eq.sous_dom.or.numtra(k,ptf).eq.tout)then    ! numero des elements 
          if(nume(nue).gt.0)then
            call encod(dble(nume(nue)),1.D0,buf,lbuf)
            call txt3d('['//buf(1:lbuf)//']',lbuf+2
     +                 ,bary(1),bary(2),bary(3))
          endif
        endif
        if(numtra(k,ptf).eq.faces.or.numtra(k,ptf).eq.tout)then    ! numero des elements 
          call encod(dble(nue),1.D0,buf,lbuf)
          call txt3d('('//buf(1:lbuf)//')',lbuf+2
     +                  ,bary(1),bary(2),bary(3))
        endif
        if(numtra(k,ptf).eq.aretes.or.numtra(k,ptf).eq.tout)then    ! numero des aretes 
          if(refft.gt.0)then
            call encod(dble(refft),1.D0,buf,lbuf)
            call txt3d('{'//buf(1:lbuf)//'}',lbuf+2
     +                  ,bary(1),bary(2),bary(3))
          endif
        endif
        if(numtra(k,ptf).lt.0)then     !    abs(numtra(k,ptf)) 
          do l=1,nbsom
            if(num(p(l)).eq.abs(numtra(k,ptf)))then  ! numero des sommetss 
              call encod(dble(num(p(l))),1.D0,buf,lbuf)
              call txt3d(buf(1:lbuf),lbuf,pp0(1,l),pp0(2,l),pp0(3,l))
            endif
          enddo
          if(nume(nue).eq.abs(numtra(k,ptf)))then ! numero de l'element 
            call encod(dble(nume(nue)),1.D0,buf,lbuf)
            call txt3d('['//buf(1:lbuf)//']',lbuf+2
     +                  ,bary(1),bary(2),bary(3))
          endif
        endif
      endif
      end
