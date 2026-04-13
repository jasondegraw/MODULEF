      subroutine drwlcur2(p0,nue,nuf,ptf,ptoc,pto,dim,nbsens
     +      ,coord,som,voi,typ,refe,nbs,nbe
     +      ,solut2,nbcsol,nbsol,solut2e,nbesol
     +      ,coul,markp,m,xm
     +      ,ptcur,aplcur,anfac,anelm,lmax,fpc,maxnbp,xyz,cofv,trac,isi
     +      ,typag)

c     trace de la ligne de courant passant par p0 appartenent a 
c       la face nuf de l'element nue
c       p0 est dans le repere general
c     nbsens= +- 1 dans un sens 
c     nbsens=    2 dans les 2 sens
c     si markp elle marque les points d'attachement ou de detachement
c     fpc = true  generation des points caracteristiques et des lignes de courant
c           false trace les lignes de courant a partir d'un point designe
c     trac= vecteur ou tenseur
c     isi =1 | 2 selon le vecteur propre choisi pour le tenseur
c     ATTENTION: on modifie p0 nue nuf  ....
      integer m(*)
      real xm(*)
      integer ptf,nue,nuf,ptoc,nbs,nbe,dim,nbcsol,nbsol,nbsens,nbesol
      integer coul,lmax,trac,isi,pto,typag
      integer maxnbp  ! nombre maxi de points par element
      real p0(dim)
      real coord(dim,nbs),solut2(nbcsol,nbsol),solut2e(nbcsol,nbesol)
      integer som(4,nbe),voi(4,nbe),typ(nbe),refe(nbe)
      integer ptcur(nbe),aplcur(lmax),anfac(lmax),anelm(lmax)
      logical markp,fpc
      real xyz(3,maxnbp),cofv
      include 'td2d.ins'
      external prdscl,inelm
      real prdscl
      logical inelm
c ======================================================================
      real p(3,4),vv(3,4),p0dep(3),sens,step,deb,ffin
      real tt(9,3),v0(3)
      integer i,l,k,aout,nueosc,nuedep,nufdep,nuv,nufv
      integer nueold,aoutold,nufold
      real p1(3),p2(3),dp(3)
      integer next3(3),osc,count
      integer maxcount
      parameter(maxcount=8)
      real p0osc(3),osceps,longv,cumulv,maxlen
      character*2 ptctyp
      real matp(4,4),matp1(4,4),matv(3,3),matv1(3,3),ptt(3)
      integer nbp,plc,ptl,ppl,preced,cumul,maxcumul,modflec
      integer cum1
      logical flec,bosc
      real vu(3),mvu,mv,per,per1,per2,sc
      integer nusa(2,3)  ! numero des 2 sommets de l'arete d'un triangle
      integer nusa4(2,4) ! numero des 2 sommets de l'arete d'un quadrangle
      integer nusf(3,4)  ! numero des 3 sommets d'une face 
      integer nuaf(3,4)  ! numero des 3 aretes d'une face 
      integer nusa3(2,6) ! numero des 2 sommets des 6 aretes d'un tetra
      data nusa/1,2 ,2,3 ,3,1/
      data nusa4/1,2 ,2,3 ,3,4 ,4,1/
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data nuaf/6,4,5 ,2,6,3 ,5,1,3 ,1,4,2/
      data nusa3/1,2, 1,3, 1,4, 2,3, 2,4, 3,4/
      data next3/2,3,1/
            
      if(typag.eq.solu_som)then    ! solution aux sommets
        maxcumul=maxnbp*2.*float(nbe)**(1./dim)  ! nombre maxi de points a tracer sur une ligne
      else                         ! solution aux elements
        maxcumul=nbe  ! nombre maxi de points a tracer sur une ligne
      endif
      maxlen=0.    ! longueur max a tracee
      do i=1,dim
        maxlen=maxlen+(extrem(2,i,pto)-extrem(1,i,pto))
      enddo
      maxlen=maxlen*2.  
c      print*,' maxnbp=',maxnbp,' maxcumul=',maxcumul
c     +      ,' nbe=',nbe,' dim=',dim
c     +      ,' maxlen=',maxlen
      modflec=maxnbp/6
      do k=1,dim
        p0dep(k)=p0(k)  ! point de depart de la ligne
      enddo
      nuedep=abs(nue)   ! element de depart
      nufdep=nuf        ! face de depart
      
      if(nbsens.eq.2)then
        deb=1.
        ffin=-1.
        step=-2.
      elseif(nbsens.eq.1)then
        deb=1.
        ffin=2.
        step=2.
      elseif(nbsens.eq.-1)then
        deb=-1.
        ffin=0.
        step=2.
      endif

c     pour tous les sens demandes
      do sens=deb,ffin,step
        nue=nuedep
        nuf=nufdep
        do k=1,dim
          p0(k)=p0dep(k)
          v0(k)=0.
        enddo
        osc=1
        cumul=0
        cumulv=0.
        count=0
1       continue
        if(nue.gt.0)then
          if(typag.eq.solu_som)then    ! solution aux sommets
            do l=1,3    ! les 3 sommets
              do k=1,dim
c               sommets du triangle
                p(k,l)=coord(k,som(nusf(l,nuf),nue))
              enddo
              if(trac.eq.vecteur)then
                do k=1,dim
c                 vitesse aux sommets
                  vv(k,l)=solut2(k,som(nusf(l,nuf),nue))
                enddo
              else
                do k=1,nbcsol
c                 tenseur aux sommets
                  tt(k,l)=solut2(k,som(nusf(l,nuf),nue))
                enddo
              endif
            enddo
          else          ! solution aux elements
            do l=1,3    ! les 3 sommets
              do k=1,dim
c               sommets du triangle
                p(k,l)=coord(k,som(nusf(l,nuf),nue))
              enddo
              if(trac.eq.vecteur)then
                mv=0.
                do k=1,dim
c                 vitesse a l'element
                  vv(k,l)=solut2e(k,nue)
                  mv=mv+vv(k,l)**2
                enddo
                if(mv.gt.0.)then
                  mv=sqrt(mv)
                  do k=1,dim
                    vv(k,l)=vv(k,l)/mv   ! vecteur unitair
                  enddo
                else
                  print*,'drwlcur2: PB vecteur solu_elm NUL?'
     +                          ,(vv(k,l),k=1,dim)
                endif
              else
                do k=1,nbcsol
c                 tenseur a l'element
                  tt(k,l)=solut2e(k,nue)
                enddo
              endif 
            enddo
          endif
          mvu=0.
          do k=1,dim
            mvu=mvu+(p(k,3)-p(k,1))**2
          enddo
          per=sqrt(mvu)
          do l=1,2
            mvu=0.
            do k=1,dim
              mvu=mvu+(p(k,l)-p(k,l+1))**2
            enddo
            per=max(per,sqrt(mvu))   ! le + grand cote
          enddo
          if(typag.eq.solu_som)then    ! solution aux sommets
            osceps=per/8192.     ! limite de deplacement pour oscillations
          else          ! solution aux elements
            osceps=per/1024.     ! limite de deplacement pour oscillations
            do l=1,3
              do k=1,dim
                vv(k,l)=vv(k,l)*per/2   ! vecteur de la taille de l'element
              enddo
            enddo
          endif
          if(dim.eq.3)then
c            print*,'DRWLCUR2: TRIANGLE: p0=',p0,' nue=',nue
c     +            ,' nuf=',nuf
c            print*,'  p1=',(p(k,1),k=1,dim)
c            print*,'  p2=',(p(k,2),k=1,dim)
c            print*,'  p3=',(p(k,3),k=1,dim)
c            print*,'  v1=',(vv(k,1),k=1,dim)
c            print*,'  v2=',(vv(k,2),k=1,dim)
c            print*,'  v3=',(vv(k,3),k=1,dim)
c            call thick(0.6)
c            call mov3to(p(1,1),p(2,1),p(3,1))
c            call lin3to(p(1,2),p(2,2),p(3,2))
c            call lin3to(p(1,3),p(2,3),p(3,3))
c            call lin3to(p(1,1),p(2,1),p(3,1))
c           on se met dans le repere du triangle
            call rpr(p(1,1),p(1,2),p(1,3),matp,matp1,matv,matv1)
            call prmp3(matp,p(1,1),p(1,2),p(1,3))
            call prmp1(matp,p0)
            if(trac.eq.vecteur)call prmv3(matv,vv(1,1),vv(1,2),vv(1,3))
          endif
          call thick(0.01)
c         trace de la ligne dans l'element courant
          call aprxlcur(p(1,1),p(1,2),p(1,3),p0,v0,
     +        vv(1,1),vv(1,2),vv(1,3),tt(1,1),tt(1,2),tt(1,3)
     +        ,dim,aout,sens,ptf,coul,matp1,matv1
     +        ,xyz,nbp,maxnbp,flec,cofv,trac,isi,longv,typag,mv)
          cum1=cumul  ! ancient cumul
          cumul=cumul+nbp  ! cumul des points a tracer sur la ligne
          cumulv=cumulv+longv ! longueur tracee
cx         print*,'sortie de ',nue,' nuf=',nuf,' par aout=',aout,' p0=',p0
cx     +        ,' sens=',sens,' nbp=',nbp,' cumul=',cumul
cx     +          ,' cumulv=',cumulv
          if(dim.eq.3.and.nbp.gt.1)then
            if(.not.fpc)then  ! trace la ligne 
               call mov3to(xyz(1,1),xyz(2,1),xyz(3,1))
               do k=2,nbp
                 call lin3to(xyz(1,k),xyz(2,k),xyz(3,k))
               enddo
               if((flec.or.cumul/modflec.gt.cum1/modflec).and.nbp.gt.3)
     +         then  ! trace une fleche
                 if(sens.gt.0.)then
                   do k=1,3
                     ptt(k)=xyz(k,nbp/2)
                     vu(k) =cofv*(xyz(k,nbp/2 +1)-ptt(k))
                   enddo
                 else
                   do k=1,3
                     ptt(k)=xyz(k,nbp/2)
                     vu(k) =cofv*(ptt(k)-xyz(k,nbp/2 +1))
                   enddo
                 endif
                 call flec3(ptt(1),ptt(2),ptt(3),vu(1),vu(2),vu(3),
     +                   4,coul,coul) ! fleche sans queue
               endif
            else  ! generation de la ligne  
c             generation de la ligne de courant dans l'element nue, nuf
c             adresse dans anelm et anfac:   ptcur(nue)
              if(ptcur(nue).eq.0)then
c                print*,'drwlcur2:probleme 0 nue=',nue,' nbp=',nbp
c     +                ,' ptcur=',ptcur(nue)
                return
              endif
              if(anelm(ptcur(nue)).ne.nue)then
                print*,'drwlcur2:probleme 1 nue=',nue,' nbp=',nbp
     +                ,' ptcur=',ptcur(nue),' anelm=',anelm(ptcur(nue))
                return
              endif
              ptl=0
              do i=0,3  ! recherche de la face  nuf
                if(  anelm(ptcur(nue)+i).eq.nue
     +          .and.anfac(ptcur(nue)+i).eq.nuf)then
                  ptl=ptcur(nue)+i
                endif
              enddo
              if(ptl.eq.0)then
                print*,'drwlcur2:probleme 2 nue=',nue,' nbp=',nbp
     +               ,' ptcur=',ptcur(nue)
     +               ,' nuf=',nuf,' anfac=',(anfac(ptcur(nue)+i),i=0,3)
                return
              endif
              ppl=aplcur(ptl)
              preced=0
30            continue
              if(ppl.eq.0)then
                call aldyalc(m,5+3*nbp,plc,'drwlcur2 plc1') 
                if(plc.le.0)then
                  print*,'DRWLCUR2:ERREUR ALLOCATEUR POUR PLC'
                  return
                endif
                m(plc)=0  !  next
                m(plc+1)=-1   ! type ligne caracteristique
                m(plc+2)=sens
                if(flec)then  ! si on doit tracer une fleche
                  m(plc+3)=1
                else
                  m(plc+3)=0
                endif
                m(plc+4)=nbp
                l=4
                do i=1,nbp
                  do k=1,3
                    l=l+1
                    xm(plc+l)=xyz(k,i)
                  enddo
                enddo
                if(preced.gt.0)then
                  m(preced)=plc
                else
                  aplcur(ptl)=plc
                endif
              else
                preced=ppl
                ppl=m(ppl)
                goto  30
              endif
            endif
          endif
          if(aout.eq.0)then
            print*,'ON N''A PAS TROUVE DE SORTIE A L''ELEMENT',nue      #FR
c           print*,'WE DO NOT FIND HOW TO EXIT THE ELEMENT',nue         #GB
            goto 2
          endif
           
          if(dim.eq.3)then
            call prmp1(matp1,p0) ! on remet p0 dans les coordonnees generales
          endif

          if(osc.eq.1)then
            nueosc=abs(nue)
            do k=1,dim
              p0osc(k)=p0(k)
            enddo
          endif
          nueold=abs(nue)
          nufold=nuf
          aoutold=aout

          if(typ(nue).eq.triangle)then
c           element suivant  :  si nue <0 on change de sous domaine
            nue=abs(voi(aout,nue))
          elseif(typ(nue).eq.tetraedre)then
c           aout = numero de l'arete dans le triangle ( face nuf de nue)
            call vois_peau(nue,nuf,aout,nuv,nufv,som,voi,nbe)
            nue=nuv
            if(nue.ne.0)then  ! si ce voisin existe 
              nuf=nufv
            else
              nue=0
            endif
          endif

          if(nue.eq.0.and.markp)then  ! si l'element suivant est exterieur
            print*,' point de detachement ou d''attachement'            #FR
c           print*,' detachement or attachement point'                  #GB
            if(sens.gt.0.)then
              ptctyp='at'
            else
              ptctyp='de'
            endif
            if(dim.eq.2)then
              call txt2d(ptctyp,2,p0(1),p0(2))
            else
cx              call txt3d(ptctyp,2,p0(1),p0(2),p0(3))
            endif
          endif
          osc=next3(osc) ! suivant de osc
          bosc=(osc.eq.3) .and. (nue.eq.nueosc)
          per=0.
          do k=1,dim
            per=per+(p0osc(k)-p0(k))**2
          enddo
          if(per.gt.0.)per=sqrt(per)
          bosc=bosc .and. (per.lt.osceps)
          if(bosc.or.cumul.ge.maxcumul.or.cumulv.ge.maxlen)then
           if(cumul.lt.maxcumul.and.cumulv.lt.maxlen)then
            if(typag.eq.solu_som)then    ! solution aux sommets
              print*,'SOLUTION AUX SOMMETS: ON OSCILLE????'             #FR
c             print*,'SOLUTION AT VERTEX: OSCILLATIONS????'             #GB
            elseif(typag.eq.solu_elm.and.trac.eq.vecteur)then
              count=count+1
              print*,'SOLUTION PAR ELEMENT:SUIVI D''UNE ARETE????'      #FR
c             print*,'SOLUTION AT ELEMENT:JUST ON A EDGE????'           #GB
     +              ,' count=',count         
cx              print*,' aout',aoutold,' nue',nueold,' v0',v0,' sens',sens
              if(count.gt.maxcount)then
                print*,'count',count,' >',maxcount,': ABANDON'          #FR
c               print*,'count',count,' >',maxcount,': WE LEAVE'         #GB
                goto 2
              endif
              if(dim.eq.2)then
                dp(3)=0.
                v0(3)=0.
              endif
              do k=1,dim
                v0(k)=sens*vv(k,1)
              enddo
              do k=1,dim
                if(v0(k).ne.0.)then
                  goto 222
                endif
              enddo
              print*,'VITESSE NULLE: ABANDON'                           #FR
c             print*,'NUL SPEED. WE LEAVE'                              #GB
              goto 2
222           continue
              do k=1,dim
                p1(k)=p(k,nusa(1,aoutold))
                p2(k)=p(k,nusa(2,aoutold))
              enddo
              if(dim.eq.3)then
                call prmp1(matp1,p1) ! on remet p1 dans les coordonnees generales
                call prmp1(matp1,p2) ! on remet p2 dans les coordonnees generales
                call prmv1(matv1,v0) ! on remet v0 dans les coordonnees generales
              endif
              do k=1,dim
                dp(k)=p2(k)-p1(k)
              enddo
cx              print*,'p1=',p1,' p2=',p2
cx              print*,'dp=',dp,' prdscl=',prdscl(dp,v0),' osceps',osceps
cx              print*,'p0=',p0,' v0',v0
              per1=0.
              per2=0.
              do k=1,dim
                per1=per1+(p0(k)-p1(k))**2
                per2=per2+(p0(k)-p2(k))**2
              enddo
              if(per1.gt.0.)per1=sqrt(per1)
              if(per2.gt.0.)per2=sqrt(per2)
              if(per1.lt.osceps.or.per2.lt.osceps)then
                print*,'ON BLOQUE SUR P1 OU P2: ABANDON'                #FR
c               print*,'WE STOP ON P1 OR P2 :WE LEAVE'                  #GB
                goto 2
              endif
cx              print*,' per1=',per1,' per2=',per2
cx     +              ,' ||dp||',sqrt(dp(1)**2+dp(2)**2)
cx     +              ,' ||dp*osc||',osceps*sqrt(dp(1)**2+dp(2)**2)
              if(dim.eq.2)then
                call mov2to(p0(1),p0(2))
              else
                if(.not.fpc)then
                  call mov3to(p0(1),p0(2),p0(3))
                endif
              endif
              sc=prdscl(dp,v0)
              if(sc.eq.0.)then
                print*,'V0=',v0,' PERPENDICULAIRE A P1,P2: ABANDON'     #FR
c               print*,'V0=',v0,' PERPENDICULAR TO P1,P2: WE LEAVE'     #GB
                goto 2
              else
                if(sc.lt.0.)then
                  do k=1,dim
                    p2(k)=p1(k)
                    dp(k)=-dp(k)
                  enddo
                endif
                if(dim.eq.2)then
                  call lin2to(p2(1),p2(2))
                else
                  if(.not.fpc)then
                    call lin3to(p2(1),p2(2),p2(3))
                  else ! generation 
                    ptl=0
                    do i=0,3  ! recherche de la face  nuf
                      if(  anelm(ptcur(nue)+i).eq.nue
     +                .and.anfac(ptcur(nue)+i).eq.nuf)then
                        ptl=ptcur(nue)+i
                      endif
                    enddo
                    ppl=aplcur(ptl)
                    preced=0
40                  continue
                    if(ppl.eq.0)then
                      call aldyalc(m,5+3*nbp,plc
     +                                   ,'drwlcur2 solu_elm plc2') 
                      if(plc.le.0)then
                        print*,'DRWLCUR2:ERREUR ALLOCATEUR POUR PLC'    #FR
c                       print*,'DRWLCUR2:ERROR ALLOCATING PLC'          #GB
                        return
                      endif
                      m(plc)=0  !  next
                      m(plc+1)=-1   ! type ligne caracteristique
                      m(plc+2)=sens
                      if(flec)then
                        m(plc+3)=1
                      else
                        m(plc+3)=0
                      endif
                      m(plc+4)=2  ! 2 points a generer  p0 et p2
                      l=4
                      do k=1,3
                         l=l+1
                         xm(plc+l)=p0(k)
                      enddo
                      do k=1,3
                         l=l+1
                         xm(plc+l)=p2(k)
                      enddo
                      if(preced.gt.0)then
                        m(preced)=plc
                      else
                        aplcur(ptl)=plc
                      endif
                    else
                      preced=ppl
                      ppl=m(ppl)
                      goto  40
                    endif
                  endif
                endif
                do k=1,dim
                  p0(k)=p2(k)+dp(k)*osceps
                enddo
              endif
              if(dim.eq.3)then
                call prmp1(matp,p0)
              endif
              if(inelm(p0,nue,nuf,dim,coord,som,voi,typ,nbs,nbe))then
                goto 1
              else
                print*,'ON A PERDU LA TRACE..'                          #FR
c               print*,'WE LOOSE TRACK..'                               #GB
              endif
            endif
cx              call instxt(outfil,'ON OSCILLE ?...')
cx              call afftxt(outfil)
cx              print*,' nue=',nue,' nueosc=',nueosc
cx     +            ,' cumul=',cumul
cx              print*,'sortie de ',nue,' nuf=',nuf,' par aout=',aout
cx     +              ,' p0=',p0,' sens=',sens,' nbp=',nbp,' cumul=',cumul
cx     +              ,' cumulv=',cumulv
cx              print*,'  drwlcur2:cumul=',cumul,' > ',maxcumul
cx     +              ,' .OR.  cumulv=',cumulv,' > ',maxlen
cx     +              ,' .OR.  per=',per,' < osceps=',osceps
cx              print*,'     nue=',nuedep,' nuf=',nufdep,' maxnbp=',maxnbp
cx     +                  ,' nbe=',nbe
cx              print*,'     osc=',osc,' nue=',nue,' nueosc=',nueosc
cx     +                 ,' bosc=',bosc,' longv=',longv
cx            print*,'    p0=',p0,'   p0osc=',p0osc
cx            print*,' dp   =',(abs(p0(k)-p0osc(k)),k=1,dim)
cx            do k=1,dim
cx              if(p0(k).gt.0.)then
cx                print*,' k=',k,' dp/p =',abs(p0(k)-p0osc(k))/p0(k)
cx              endif
cx            enddo
           endif
          else
            goto 1
          endif
        endif
2       continue
      enddo    ! pour les 2 sens
      end
