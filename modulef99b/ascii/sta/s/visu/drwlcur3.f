      subroutine drwlcur3(p0,nue,ptf,ptoc,pto,dim,nbsens
     +      ,coord,som,voi,typ,refe,nbs,nbe
     +      ,solut2,nbcsol,nbsol,solut2e,nbesol,coul,m,xm
     +      ,ptcur,aplcur,anfac,anelm,lmax,maxnbp,xyz,cofv
     +      ,typag)

c     trace de la ligne de courant passant par p0 appartenent au
c       tetraedre nue
c       p0 est dans le repere general
c     nbsens= +- 1 dans un sens 
c     nbsens=    2 dans les 2 sens
      integer m(*)
      real xm(*)
      integer ptf,nue,ptoc,pto,nbs,nbe,dim,nbcsol,nbsol,nbsens
      integer coul,lmax,nbesol,typag
      integer maxnbp  !  nombre maxi de points par elements
      real xyz(3,maxnbp),cofv
      real p0(dim)
      real coord(dim,nbs),solut2(nbcsol,nbsol),solut2e(nbcsol,nbesol)
      integer som(4,nbe),voi(4,nbe),typ(nbe),refe(nbe)
      integer ptcur(nbe),aplcur(lmax),anfac(lmax),anelm(lmax)
      include 'td2d.ins'
c ======================================================================
      real p(3,4),vv(3,4),p0dep(3),sens,step,deb,ffin
      integer l,k,aout,nueosc,nuedep
      integer next3(3),osc
      real p0osc(3)
      real ptt(3),longv
      integer nbp,cumul,cumulv,maxcumul,modflec,maxlen
      logical flec,bosc
      real vu(3),mvu
      data next3/2,3,1/
            
      
      maxcumul=maxnbp*2.*float(nbe)**(1./dim)  ! nombre maxi de points a tracer sur une ligne
      maxlen=0.    ! longueur max a tracee
      do k=1,dim
        maxlen=maxlen+(extrem(2,k,pto)-extrem(1,k,pto))
      enddo
      maxlen=maxlen*2.  
      modflec=maxnbp/6
      do k=1,dim
        p0dep(k)=p0(k)  ! point de depart de la ligne
      enddo
      nuedep=abs(nue)   ! element de depart
      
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
        do k=1,dim
          p0(k)=p0dep(k)
        enddo
        osc=1
        cumul=0
        cumulv=0.

1       continue
        if(nue.gt.0)then
          do l=1,4
            do k=1,dim
c             sommets du tetraedre
              p(k,l)=coord(k,som(l,nue))
              if(typag.eq.solu_som)then
c               vitesse aux sommets
                vv(k,l)=solut2(k,som(l,nue))
              else
c               vitesse a l'element
                vv(k,l)=solut2e(k,nue)
              endif
            enddo
          enddo
c         trace de la ligne dans l'element courant
          call aprxlcur4(p(1,1),p(1,2),p(1,3),p(1,4),p0
     +        ,vv(1,1),vv(1,2),vv(1,3),vv(1,4)
     +        ,dim,aout,sens,ptf,coul,xyz,nbp,maxnbp,flec,longv)
          cumul=cumul+nbp  ! cumul des points a tracer sur la ligne
          cumulv=cumulv+longv ! longueur tracee
c          print*,'sortie de ',nue,' par aout=',aout,' p0=',p0
c     +        ,' sens=',sens,' nbp=',nbp,' cumul=',cumul
c     +          ,' cumulv=',cumulv
          if(nbp.gt.1)then  ! trace la ligne 
            call mov3to(xyz(1,1),xyz(2,1),xyz(3,1))
            do k=2,nbp
              call lin3to(xyz(1,k),xyz(2,k),xyz(3,k))
            enddo
            if(flec.or.mod(cumul,modflec).eq.0)then  ! trace une fleche
              mvu=0. ! module de vu
              if(sens.gt.0)then
                do k=1,3
                  ptt(k)=xyz(k,nbp/2)
                  vu(k) =xyz(k,nbp/2 +1)-ptt(k)
                  mvu=mvu+vu(k)**2
                enddo
              else
                do k=1,3
                  ptt(k)=xyz(k,nbp/2)
                  vu(k) =ptt(k)-xyz(k,nbp/2 +1)
                  mvu=mvu+vu(k)**2
                enddo
              endif
              do k=1,3
                if(mvu.ne.0.)then
                  vu(k)=cofv*vv(1,k)*vu(k)/mvu
                endif
              enddo
              if(mvu.ne.0.)then
                call flec3(ptt(1),ptt(2),ptt(3),vu(1),vu(2),vu(3),
     +                   4,coul,coul) ! fleche sans queue
              endif
            endif
          endif
          if(aout.eq.0)then
c            print*,'ON N''A PAS TROUVE DE SORTIE A L''ELEMENT',nue
            goto 2
          endif
          if(osc.eq.1)then
            nueosc=abs(nue)
            do k=1,dim
              p0osc(k)=p0(k)
            enddo
          endif

c         element suivant  :  si nue <0 on change de sous domaine
          nue=abs(voi(aout,nue))

          osc=next3(osc) ! suivant de osc
          bosc=osc.eq.3.and.nue.eq.nueosc
          do k=1,dim
            if(p0(k).gt.1.)then
              bosc=bosc.and.abs((p0osc(k)-p0(k))/p0(k)).lt.1.e-4
            else
              bosc=bosc.and.abs(p0osc(k)-p0(k)).lt.1.e-4
            endif
          enddo
          if(bosc.or.cumul.gt.maxcumul.or.cumulv.gt.maxlen)then
            if(cumul.gt.maxcumul.or.cumulv.gt.maxlen)then
              print*,' drwlcur3:  cumul=',cumul,' > ',maxcumul
     +              ,'.OR.  cumulv=',cumulv,' > ',maxlen
     +          ,' nue=',nuedep,' maxnbp=',maxnbp,' nbe=',nbe
            endif
c              call instxt(outfil,'ON OSCILLE ?...')
c              call afftxt(outfil)
c            print*,'ON OSCILLE ?... nue=',nue,' nueosc=',nueosc
c     +            ,' cumul=',cumul
c            print*,'    p0=',p0,'   p0osc=',p0osc
c            do k=1,dim
c              if(p0(k).gt.1.)then
c                print*,' k=',k,' dp/p =',(p0(k)-p0osc(k))/p0(k)
c              else
c                print*,' k=',k,' dp   =',p0(k)-p0osc(k)
c              endif
c            enddo
          else
            goto 1
          endif
        endif
2       continue
      enddo    ! pour les 2 sens
      end
