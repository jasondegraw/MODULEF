      subroutine criticaltri( ptf,pto,ptoc,dim
     +      ,coord,som,voi,typ,nbs,nbe
     +      ,solut2,nbcsol,nbsol,coul1,coul2
     +      ,ptcur,aplcur,anfac,anelm,lmax
     +      ,p,vv,tt,nue,nuf,res,cofv,trac,isi)
      integer ptf,pto,ptoc,nbs,nbe,dim,nbcsol,nbsol,coul1,coul2,lmax
      real coord(dim,nbs),solut2(nbcsol,nbsol)
      integer som(4,nbe),voi(4,nbe),typ(nbe)
      integer ptcur(nbe),aplcur(lmax),anfac(lmax),anelm(lmax)
      real p(3,4),vv(3,4),cofv
      real tt(9,3)
      integer nue,nuf,res,trac,isi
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
      real prdscl
      external on_peau,prdscl,on_arete
      logical on_peau,on_arete
c ======================================================================
      integer i,k,nbsens,nue1,nuf1,coul
      real p0(2),pt(2),vp1(2),vp2(2),r1,r2,dd,ddmin(4),rmin
      real angpeau,coslim,eps
      real matp(4,4),matp1(4,4),matv(3,3),matv1(3,3),ptt(3),ptt0(3)
      character*2 ptctyp
      integer ptl,plc,preced,ppl
      integer maxnbp
      parameter(maxnbp=333)
      real xyz(3,maxnbp),d1(3),d2(3),v1(3),v2(3)
      integer na,nr,fa,fr,pc,ps,o0,o1
      parameter(na=1,nr=2,fa=3,fr=4,pc=5,ps=6,o0=0,o1=10)
      integer nusa(2,3)  ! numero des 2 sommets de l'arete d'un triangle
      data nusa/1,2 ,2,3 ,3,1/
      data angpeau/0.8/  !  limite angulaire des angles de la peau  ( c'est un cos )
      data coslim /0.9/  !  limite angulaire des angles  peau/vecteur propres
      data eps/1.e-7/      

      res=1   ! retour pas ok
      if(dim.eq.3)then
c           on se met dans le repere du triangle
c            print*,'triangle dans repere general:'
c            print*,'   p1=',(p(k,1),k=1,3)
c            print*,'   p2=',(p(k,2),k=1,3)
c            print*,'   p3=',(p(k,3),k=1,3)
            call rpr(p(1,1),p(1,2),p(1,3),matp,matp1,matv,matv1)
            call prmp3(matp,p(1,1),p(1,2),p(1,3))
            call prmv3(matv,vv(1,1),vv(1,2),vv(1,3))
c            print*,'matp=',matp
c            print*,'triangle dans son propre repere:  Z=0.'
c            print*,'   p1=',(p(k,1),k=1,3)
c            print*,'   p2=',(p(k,2),k=1,3)
c            print*,'   p3=',(p(k,3),k=1,3)
c            print*,'   v1=',(vv(k,1),k=1,3)
c            print*,'   v2=',(vv(k,2),k=1,3)
c            print*,'   v3=',(vv(k,3),k=1,3)
      endif
      call critictri(p(1,1),p(1,2),p(1,3)
     +                ,vv(1,1),vv(1,2),vv(1,3)
     +                ,tt(1,1),tt(1,2),tt(1,3)
     +    ,ptctyp,pt,vp1,vp2,r1,r2,maxnbp,dim,trac,isi,ddmin)
      if(ptctyp.ne.'00')then
        if(isi.eq.1)then
          coul=coul1
        else
          coul=coul2
        endif
        call ligh3(-1,-1,coul)
        coul=-1 ! ne pas changer de couleur
        if(dim.eq.2)then
c         verification que ce point n'est pas sur une arete frontiere
c             (cas des condition aux limites nulles)
          if(on_peau(pt,coord,som,voi,nbs,nbe,nue,ptctyp,d1,d2))then
             if(ptctyp.ne.'PS')then
               print*,'          "',ptctyp,'"  SUR PEAU'
     +               ,': ELLIMINE',' pt=',pt
               goto 100
             else
               d1(3)=0.
               d2(3)=0.
               if(abs(prdscl(d1,d2)).le.angpeau)then
c                angle sur la peau 
                 print*,'        d1.d2=',prdscl(d1,d2)
                 print*,'        "',ptctyp,'"  SUR ANGLE PEAU'
     +               ,': ELLIMINE',' pt=',pt
                 goto 100
               endif               
c               print*,'    r1=',r1,'  r2=',r2
               dd=sqrt(vp1(1)**2+vp1(2)**2)
               do i=1,2
                 v1(i)=vp1(i)/dd
               enddo
               dd=sqrt(vp2(1)**2+vp2(2)**2)
               do i=1,2
                 v2(i)=vp2(i)/dd
               enddo
               v1(3)=0.
               v2(3)=0.
               print*,'        v1=',v1,'  v2=',v2
               print*,'        d1.d2=',abs(prdscl(d1,d2))
               print*,'        v1.d1=',abs(prdscl(v1,d1))
               print*,'        v2.d1=',abs(prdscl(v2,d1))
c               call ctrtxt(0.5,0.5)
c               call txt2d(ptctyp,2,pt(1),pt(2))
c               call ctrtxt(0.,0.)
               if(abs(prdscl(v1,d1)).gt.coslim
     +            .or.abs(prdscl(v2,d1)).gt.coslim)then  ! vecteur propre // peau
                 if(abs(prdscl(v1,d1)).lt.coslim
     +             .or.abs(prdscl(v2,d1)).lt.coslim)then  ! vecteur propre interne
c                  on accepte ce point selle
                   print*,'        "',ptctyp,'"  SUR PEAU'
     +                   ,': ACCEPTE',' pt=',pt
                 else
c                  pas de vecteur propre interne
                   print*,'        "',ptctyp,'"  SUR PEAU'
     +             ,' PAS DE VECTEUR PROPRE INTERNE: ELLIMINE',' pt=',pt
                   goto 100
                 endif
               else
c                pas de vecteur propre // a la peau
                 print*,'          "',ptctyp,'"  SUR PEAU'
     +            ,' PAS DE VECTEUR PROPRE // PEAU: ELLIMINE',' pt=',pt
                 goto 100
               endif
             endif
          endif
        endif

c       marque ce point critique   pt  ---> ptt
        ptt(3)=0.
        do k=1,2
          ptt(k)=pt(k)
        enddo
        if(dim.eq.2)then
c          call txt2d('*',1,pt(1),pt(2))
        else   !  dim = 3
c         on met le point critique dans les coordonnees generales
          call prmp1(matp1,ptt)   
c          call txt3d('*',1,ptt(1),ptt(2),ptt(3))
c         adresse dans anelm et anfac:   ptcur(nue)
          if(ptcur(nue).eq.0)then
c            print*,'criticaltri:probleme 0 nue=',nue
c     +               ,' ptcur=',ptcur(nue)
            goto 100
          endif
          if(anelm(ptcur(nue)).ne.nue)then
            print*,'criticaltri:probleme 1 nue=',nue
     +               ,' ptcur=',ptcur(nue),' anelm=',anelm(ptcur(nue))
            goto 100
          endif
          ptl=0
          do i=0,3  ! recherche de la face   nuf
            if(  anelm(ptcur(nue)+i).eq.nue
     +      .and.anfac(ptcur(nue)+i).eq.nuf)then
              ptl=ptcur(nue)+i
            endif
          enddo
          if(ptl.eq.0)then
            print*,'criticaltri:probleme 2 nue=',nue
     +                ,' ptcur=',ptcur(nue)
     +                ,'nuf=',nuf,' anfac=',(anfac(ptcur(nue)+i),i=0,3)
            goto 100
          endif
c         teste si point critic sur arete ou point et que c'est anguleux
          if(on_arete(ptt,coord,som,voi,nbs,nbe,nue,nuf,ptctyp,d1,d2))
     +    then
            if(ptctyp.ne.'PS')then
cx               print*,'       "',ptctyp,'"  SUR ARETE OU SOMMET 3D'
cx     +               ,': ELLIMINE',' pt=',pt,' ptt=',ptt
               goto 100
cx            else
cx               print*,'       "',ptctyp,'"  SUR ARETE OU SOMMET 3D'
cx               if(abs(r1*r2).le.eps)then
cx                 print*,'          r1=',r1,' r2=',r2,' ddmin=',ddmin
cx                 print*,'          r1.r2=',abs(r1*r2),' < ',eps
cx                 print*,'        "',ptctyp,'"  VALEURS PROPRES'
cx     +               ,': ELLIMINE',' pt=',pt
cx                 goto 100
cx               elseif(abs(prdscl(d1,d2)).le.angpeau)then
cxc                angle sur la peau 
cx                 print*,'          d1=',d1,' d2=',d2
cx                 print*,'          d1.d2=',prdscl(d1,d2)
cx                 print*,'          r1=',r1,' r2=',r2
cx                 print*,'        "',ptctyp,'"  SUR ANGLE PEAU'
cx     +               ,': ELLIMINE',' pt=',pt
cx                 goto 100
cx               endif
            endif
          endif
          if(ptctyp.eq.'PS' .and. abs(r1*r2).le.eps)then
            print*,'"',ptctyp,'"  VALEURS PROPRES'
     +          ,': ELLIMINE',' pt=',pt
            print*,'          r1=',r1,'   r2=',r2
            print*,'          ddmin=',ddmin
            print*,'          r1.r2=',abs(r1*r2),' < ',eps
            print*,'          vp1=',vp1,' vp2=',vp2
            goto 100
          endif
           
          if(ptctyp.eq.'PS')then
            print*,'"',ptctyp,'" : ACCEPTE'
     +          ,' pt=',pt,' ptt=',ptt,' nue=',nue,' nuf=',nuf
c            print*,'          d1=',d1,' d2=',d2
            print*,'          r1=',r1,' r2=',r2
            print*,'          ddmin=',ddmin
            print*,'          r1.r2=',abs(r1*r2),' > ',eps
            print*,'          vp1=',vp1,' vp2=',vp2
          endif
          ppl=aplcur(ptl)
          preced=0
30        continue
          if(ppl.eq.0)then
            call aldyalc(m,5,plc,'criticaltri plc') 
            if(plc.le.0)then
              print*,'CRITICALTRI:ERREUR ALLOCATEUR POUR PLC'
              return
            endif
            m(plc)=0  !  next
            if(ptctyp.eq.'Fr')then
              m(plc+1)=fr
            elseif(ptctyp.eq.'Fa')then
              m(plc+1)=fa
            elseif(ptctyp.eq.'PC')then
              m(plc+1)=pc
            elseif(ptctyp.eq.'Nr')then
              m(plc+1)=nr
            elseif(ptctyp.eq.'Na')then
              m(plc+1)=na
            elseif(ptctyp.eq.'PS')then
              m(plc+1)=ps
            elseif(ptctyp.eq.'??')then
              m(plc+1)=o1
            endif
            xm(plc+2)=ptt(1)
            xm(plc+3)=ptt(2)
            xm(plc+4)=ptt(3)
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
      if(ptctyp.eq.'PS')then  !  point selle
c       trace les ligne speciales
c       elles partent du point selle dans les directions des vecteurs propres
c       elles rejoignent les autres points critiques
        do i=-1,1,2  ! pour les 2 directions des vecteurs propres
c         p0= point de depart pour vecteur propre 1
          do k=1,2
            p0(k)=pt(k)+i*vp1(k)
          enddo
          if(r1.lt.0.)then  ! entrante
            nbsens=-1
          else    ! sortante
            nbsens=1
          endif
          nue1=nue
          nuf1=nuf
          do k=1,2
            ptt0(k)=p0(k)
          enddo
          if(dim.eq.3)then
            ptt0(3)=0.
c           on  met P0 dans les coordonnees generales --> ptt0
            call prmp1(matp1,ptt0)   
          endif
          call drwlcur2(ptt0,nue1,nuf1,ptf,ptoc,pto,dim,nbsens
     +     ,coord,som,voi,typ
     +     ,m(adrefe(pto)),nbs,nbe,solut2,nbcsol,nbsol,solut2,nbsol
     +     ,coul,.false.,m,xm
     +   ,ptcur,aplcur,anfac,anelm,lmax,.true.,maxnbp,xyz,cofv,trac,isi
     +   ,solu_som)

c         p0= point de depart pour vecteur propre 2
          do k=1,2
            p0(k)=pt(k)+i*vp2(k)
          enddo
          if(r2.lt.0.)then  ! entrante
            nbsens=-1
          else    ! sortante
            nbsens=1
          endif
          nue1=nue
          nuf1=nuf
          do k=1,2
            ptt0(k)=p0(k)
          enddo
          if(dim.eq.3)then
            ptt0(3)=0.
c           on  met P0 dans les coordonnees generales  --> ptt0
            call prmp1(matp1,ptt0)   
          endif
          call drwlcur2(ptt0,nue1,nuf1,ptf,ptoc,pto,dim,nbsens
     +     ,coord,som,voi,typ
     +     ,m(adrefe(pto)),nbs,nbe,solut2,nbcsol,nbsol,solut2,nbsol
     +     ,coul,.false.,m,xm
     +   ,ptcur,aplcur,anfac,anelm,lmax,.true.,maxnbp,xyz,cofv,trac,isi
     +   ,solu_som)
            
          if(dim.eq.3)then  ! trace ligne 3d a partir du point selle peau
            if(qvoir(ptf).eq.peau_traits)then
              do k=1,2
                ptt0(k)=p0(k)
              enddo
              call prmp1(matp1,ptt0)   
              call drwlcur3(ptt0,nue1,ptf,ptoc,pto,dim,nbsens
     +         ,coord,som,voi,typ
     +         ,m(adrefe(pto)),nbs,nbe,solut2,nbcsol,nbsol,solut2,nbsol
     +         ,coul,m,xm,ptcur,aplcur,anfac,anelm,lmax,maxnbp,xyz,cofv
     +         ,solu_som)
            endif
          endif
        enddo
      endif
      if(ptctyp.ne.'00')then
        if(dim.eq.2)then
          call thick(0.8)
          call drw3tx(0.26,0.,0)
          call ligh3(-1,-1,coul)
          call ctrtxt(0.5,0.5)
          call txt2d(ptctyp,2,pt(1),pt(2))
          print*,'Point critique  : "',ptctyp,'"  en ',pt
     +            ,' nue=',nue,' nuf=',nuf
          call ctrtxt(0.,0.)
        else
c          call txt3d(ptctyp,2,ptt(1),ptt(2),ptt(3))
          print*,'Point critique peau : "',ptctyp,'"  en ',ptt
     +            ,' nue=',nue,' nuf=',nuf
        endif
      endif
100   continue
      res=0  ! retour ok
      end
