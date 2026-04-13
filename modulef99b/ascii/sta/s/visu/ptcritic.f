      subroutine ptcritic(ptf,aplcur,anfac,anelm,lmax,trac)
c     trace les points critiques (vitesse nulle) en 2D | 3D sur les FACES
      integer ptf,lmax,aplcur(lmax),anfac(lmax),anelm(lmax),trac
c     trac= vecteur ou tenseur
      include 'td2d.ins'
      include 'bds.ins'
c ======================================================================
      integer dim,nue,nbso,ptoc,ptso,pto,ptcur
      integer coul1,coul2,isi

      print*,'PTCRITIC'
      dim=dimfen(ptf)
      if(trac.eq.vecteur)then
        if(stere)then
          call setcol(1.,1.,1.)
        else
          call setcol(1.,0.,0.)   ! rouge
        endif
        call inqnco(coul1)
        if(stere)then
          call setcol(1.,1.,1.)
        else
          call setcol(1.,0.5,0.)   ! orange
        endif
        call inqnco(coul2)
      endif
c     parcourt des elements
      nue=0
      if(trac.eq.vecteur)then
        nbso=2   ! solution vectorielle
      elseif(trac.eq.tenseur.and.dim.eq.2)then   ! tenseur
        nbso=3
      endif
      ptoc=ptocc(ptf)    ! pointeur sur occurence 
1     continue              ! pour tous les objets de la fenetre 
      if(ptoc.gt.0)then
        pto=ptobj(ptoc)
        ptso=ptsolu(nbso,ptoc)
        if(ptso.gt.0)then  ! topologie + solution 
          if(typage(ptso).eq.solu_som)then    ! solution aux sommets
c            nbcobj(ptso)      ! nombre de champs de la solution
c            nbsobj(ptso)       ! nombre d'elements de la solution
c            adsol(ptso)        ! adresse de la solution 
            ptcur=ptlcur(ptoc)
            if(ptcur.eq.0)then
              ptcur=1
            endif
            if(trac.eq.vecteur)then
              call critical2( ptf,pto,ptoc,dim ,xm(adcoor(pto))
     +        ,m(adsom(pto)),m(advoi(pto)),m(adtyp(pto))
     +        ,nbsobj(pto),nbeobj(pto)
     +        ,xm(adsol(ptso)),nbcobj(ptso),nbsobj(ptso),coul1,coul2
     +        ,m(ptcur),aplcur,anfac,anelm,lmax
     +        ,coflgv(ptf)*(10.**echlgv(ptf)),trac,1)
            elseif(trac.eq.tenseur.and.dim.eq.2)then   ! tenseur
              do isi=1,dim
                if(isi.eq.1)then
                  if(stere)then
                    call setcol(1.,1.,1.)
                  else
                    call setcol(1.,0.,1.)     ! magenta
                  endif
                  call inqnco(coul1)
                  if(stere)then
                    call setcol(1.,1.,1.)
                  else
                    call setcol(0.7,0.7,0.)   ! jaune
                  endif
                  call inqnco(coul2)
                  if(nbcolo.le.8)then
                    call draw3(1)
                  endif
                else
                  if(stere)then
                    call setcol(1.,1.,1.)
                  else
                    call setcol(0.,1.,1.)   ! cyan
                  endif
                  call inqnco(coul1)
                  if(stere)then
                    call setcol(1.,1.,1.)
                  else
                    call setcol(0.,1.,0.)    ! vert
                  endif
                  call inqnco(coul2)
                  if(nbcolo.le.8)then
                    call draw3(2)
                  endif
                endif
                call critical2( ptf,pto,ptoc,dim ,xm(adcoor(pto))
     +          ,m(adsom(pto)),m(advoi(pto)),m(adtyp(pto))
     +          ,nbsobj(pto),nbeobj(pto)
     +          ,xm(adsol(ptso)),nbcobj(ptso),nbsobj(ptso),coul1,coul2
     +          ,m(ptcur),aplcur,anfac,anelm,lmax
     +          ,coflgt(ptf)*(10.**echlgt(ptf)),trac,isi)
              enddo
            endif
          else     ! solution aux elements 
          endif
        endif
        ptoc=nxtocc(ptoc)
        goto 1
      endif
      call thick(0.01)
      end
