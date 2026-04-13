      subroutine aprxlcur(p1,p2,p3,p0,vitold,v1,v2,v3,t1,t2,t3
     +       ,dim,out,sens,ptf
     +       ,coul,matp1,matv1,xyz,nbp,maxnbp,flec,cofv,trac,isi
     +       ,longv,typag,mv)
      integer dim,out,ptf,coul,trac,isi,typag
      real p1(dim),p2(dim),p3(dim),p0(dim),vitold(dim)
      real v1(dim),v2(dim),v3(dim)
      real t1(dim*dim),t2(dim*dim),t3(dim*dim)
      real sens,matv1(3,3),matp1(4,4),cofv,longv
      integer nbp,maxnbp
      logical flec
      real xyz(3,maxnbp)   ! en 3d coordonnees des points generes
      real mv   ! module de la vitesse par element
c     p1,p2,p3 sommets du triangle
c     v1,v2,v3 vecteurs aux sommets du triangle
c     t1,t2,t3 tenseurs aux sommets du triangle
c     p0 point de depart
c     trac= vecteur ou tenseur
c     isi =1 | 2 selon le vecteur propre choisi pour le tenseur
c     COORDONNEES DANS LE REPERE LIE AU TRIANGLE ( 2D )
c     en sortie:
c         p0
c         xyz, nbp  en 3d tableau des points de la ligne
c         longv = longueur tracee dans l'element
      include 'td2d.ins'
      external intri
      logical intri

      real v0(3),pt(2),vv(2,3),val,nvit(2),nvitold(2)
      real t0(9)
      double precision b0(3,3),cb(3)
      real ptold(2),vit(2),diff(2),ptdraw(2),ptt1(2)
      real ptt(3),mvmoy,freduc,modul
      real perimetre,ldiff,mvit,coef,mvitold
      real p01(2),p02(2),p03(2),s1,s2,s3
      integer k,l,nb,recur,modgraph,modflec,maxrecur,nbpp
      real xout1,yout1,xout2,yout2
      logical in,in2
      parameter(maxrecur=5)
        
      modflec=maxnbp/6
c     coordonnees barycentrique de P0
      call cbary3(p1,p2,p3,p0,cb)
      if(trac.eq.vecteur)then
        mvmoy=sqrt(v1(1)**2+v1(2)**2)
     +       +sqrt(v2(1)**2+v2(2)**2)
     +       +sqrt(v3(1)**2+v3(2)**2)
c       vitesse en p0
        do k=1,2
          v0(k)=sens*(v1(k)*cb(1)+v2(k)*cb(2)+v3(k)*cb(3))
        enddo      
      else  ! tenseur
        call convtv(t1,dim,1,v0,val,isi)
        mvmoy=sqrt(v0(1)**2+v0(2)**2)
        call convtv(t2,dim,1,v0,val,isi)
        mvmoy=mvmoy+sqrt(v0(1)**2+v0(2)**2)
        call convtv(t3,dim,1,v0,val,isi)
        mvmoy=mvmoy+sqrt(v0(1)**2+v0(2)**2)
c       tenseur en p0
        do k=1,dim*dim
          t0(k)=t1(k)*cb(1)+t2(k)*cb(2)+t3(k)*cb(3)
        enddo
c       conversion en vecteur (v0) du tenseur (t0)
        call convtv(t0,dim,1,v0,val,isi)
        do k=1,2
          v0(k)=sens*v0(k)
        enddo      
      endif
      mvmoy=mvmoy/3.
      call cfbary3(p1,p2,p3,b0)
      if(trac.eq.vecteur)then
        do k=1,2
          do l=1,3
            vv(k,l)=b0(1,l)*v1(k) +b0(2,l)*v2(k) +b0(3,l)*v3(k)
          enddo
        enddo
      endif
c      print*,'V0=  ',v0
c      print*,'V(0)=',vv(1,1)*p0(1)+vv(1,2)*p0(2)+vv(1,3)
c     +              ,vv(2,1)*p0(1)+vv(2,2)*p0(2)+vv(2,3)
c      print*,'a ,b ,c =',vv(1,1),vv(1,2),vv(1,3)
c      print*,'aa,bb,cc=',vv(2,1),vv(2,2),vv(2,3)
c      print*,'cb=',cb
c      call draw3(0)
cxxxxxx      call ligh3(-1,-1,coul)
      nb=0
      nbpp=0
      nbp=0
      if(dim.eq.2)then
        modgraph=1   ! en 2D on trace touts les points calcules
        call mov2to(p0(1),p0(2))
      else
        modgraph=4   ! en 3D on ne trace pas touts les points calcules
c       on  repasse dans les coordonnees generales pour generer
        ptt(3)=0.
        do k=1,2
          ptt(k)=p0(k)
        enddo
        call prmp1(matp1,ptt)   
        nbp=nbp+1
        nbpp=nbpp+1
        do k=1,3
          xyz(k,nbp)=ptt(k)
        enddo
      endif
      longv=0.
      perimetre=sqrt((p1(1)-p2(1))**2+(p1(2)-p2(2))**2)
     +         +sqrt((p2(1)-p3(1))**2+(p2(2)-p3(2))**2) 
     +         +sqrt((p1(1)-p3(1))**2+(p1(2)-p3(2))**2)
      do k=1,2
        pt(k)=p0(k)
        ptold(k)=p0(k)
        ptdraw(k)=p0(k)
        diff(k)=0.
      enddo
      ldiff=perimetre
      mvit=perimetre
      flec=.false.
      recur=0
     
1     continue
      in=intri(p1,p2,p3,pt,2)
c     pt est-il a l'interieur du triangle ?
      if( longv.le.perimetre
     +.and.mvit.ge.mvmoy*1.e-6
     +.and.nbpp. lt.maxnbp-1
     +.and.in
     +)then
        nb=nb+1
        freduc=1.
        mvitold=sqrt(vitold(1)**2+vitold(2)**2)
        if(mvitold.ne.0.)then
          do k=1,2
            nvitold(k)=vitold(k)/mvitold
          enddo
        endif
        if(trac.eq.vecteur)then
          do k=1,2
c           vitesse au point pt
            vit(k)=sens*(vv(k,1)*pt(1)+vv(k,2)*pt(2)+vv(k,3))
          enddo
        else  ! tenseur
11        continue
c         coordonnees barycentrique de pt
          call cbary3(p1,p2,p3,pt,cb)
c         tenseur en pt
          do k=1,dim*dim
            t0(k)=t1(k)*cb(1)+t2(k)*cb(2)+t3(k)*cb(3)
          enddo
c         conversion en vecteur (vit) du tenseur (t0)
          call convtv(t0,dim,1,vit,val,isi)
          do k=1,2
            vit(k)=sens*vit(k)
          enddo
c         pas de point anguleux car on ne connait que la direction du vecteur
          if(vit(1)*vitold(1)+vit(2)*vitold(2).lt.
     +      -vit(1)*vitold(1)-vit(2)*vitold(2))then
            vit(1)=-vit(1)
            vit(2)=-vit(2)
          endif    
c         pas d'angle trop grand
          mvit=sqrt(vit(1)**2+vit(2)**2)
          if(mvit.ne.0.)then
            do k=1,2
               nvit(k)=vit(k)/mvit
            enddo
          endif
          if(nvit(1)*nvitold(1)+nvit(2)*nvitold(2).lt.0.95
     +    .and.diff(1).ne.0..and.diff(2).ne.0.
     +    .and.vitold(1).ne.0..and.vitold(2).ne.0. )then
            print*,'aprxlcur: freduc=',freduc,' pt=',pt
     +            ,' nvit=',nvit,' nvitold=',nvitold
            print*,'     nvit*nvitold='
     +            ,nvit(1)*nvitold(1)+nvit(2)*nvitold(2)
            print*,'     diff=',diff
            freduc=freduc/2.
            do k=1,2
              pt(k)=pt(k)-diff(k)*freduc
            enddo
            if(freduc.gt.1.e-4.and.mvit.ge.mvmoy*1.e-6)then
              goto 11
            else
              goto 100
            endif
          endif
          vitold(1)=vit(1)
          vitold(2)=vit(2)
        endif
        mvit=sqrt(vit(1)**2+vit(2)**2)
        if(mvit.ne.0.)then
          coef=freduc*perimetre/(maxnbp*mvit)
        else
          coef=freduc
        endif
        do k=1,2
c         nouveau point pt
          pt(k)=pt(k)+vit(k)*coef  
          diff(k)=pt(k)-ptold(k)
        enddo
        ldiff=sqrt(diff(1)**2+diff(2)**2)
        longv=longv+ldiff
        if(mod(nb,modgraph).eq.0)then! trace un bout de ligne
          call posit(ptdraw(1),ptdraw(2),xout1,yout1,0) ! homologue en cm.
          call posit(pt(1),pt(2),xout2,yout2,0) ! homologue en cm.
          if(sqrt((xout1-xout2)**2+(yout1-yout2)**2).gt.0.05)then
            if(dim.eq.2)then
              call mov2to(ptdraw(1),ptdraw(2))
              call lin2to(pt(1),pt(2))
              nbp=nbp+1   
            else
c             on repasse dans les coordonnees generales pour generer
              ptt(3)=0.
              do k=1,2
                ptt(k)=pt(k)
              enddo
              call prmp1(matp1,ptt) 
              nbp=nbp+1    ! met les coordonnees en tableau
              do k=1,3
                xyz(k,nbp)=ptt(k)
              enddo
            endif
            ptdraw(1)=pt(1)
            ptdraw(2)=pt(2)
          endif
          nbpp=nbpp+1
        endif
        if(mod(nb,modflec).eq.0.and..not.flec)then !  trace une fleche
          flec=.true. 
          if(dim.eq.2)then
            do k=1,2 ! copie vit dans ptt1
              ptt1(k)=vit(k)
            enddo
            if(typag .eq. solu_elm)then
              modul=sqrt(ptt1(1)**2 + ptt1(2)**2)
              do k=1,2
                ptt1(k)=mv*ptt1(k)/modul
              enddo
            endif
            if(sens.gt.0.)then
              do k=1,2
                ptt(k)=pt(k)
                ptt1(k)=ptt(k)-cofv*ptt1(k)
              enddo
            else
              do k=1,2
                ptt(k)=ptold(k)
                ptt1(k)=ptt(k)+cofv*ptt1(k)
              enddo
            endif
            call flec2(ptt1,ptt,ptf,0) ! trace la pointe de la fleche
          endif
        endif
        do k=1,2
          ptold(k)=pt(k)
        enddo
        goto 1
      elseif(.not.in)then   ! on est dehors, on stop
        if(intri(p1,p2,p3,ptold,2))then
c         calcul plus precis du point de sortie pt
c         intersection d'un des cotes du triangle avec le segment
c                   ( pt,ptold)
          do k=1,2
            vit(k)=(pt(k)-ptold(k))/2.
            pt(k)=ptold(k)+vit(k)
          enddo
          do recur=1,maxrecur
            in2=intri(p1,p2,p3,pt,2)
            if(in2)then
              do k=1,2
                vit(k)=vit(k)/2.
                pt(k)=pt(k)+vit(k)
              enddo
            else
              do k=1,2
                vit(k)=vit(k)/2.
                pt(k)=pt(k)-vit(k)
              enddo
            endif
          enddo
201       continue
          in2=intri(p1,p2,p3,pt,2)
          if(in2)then   ! on ne veut pas de point interieur
            do k=1,2
              pt(k)=pt(k)+vit(k)
            enddo
            goto 201
          endif
        else
c          print*,'aprxlcur: cas ptold etait dehors?'
c     +          ,' ptold=',ptold,' vitold=',vitold
        endif
      else
        print*,'aprxlcur out: mvit=',mvit,' < mvmoy=',mvmoy
        print*,' .OR. longv=',longv,' > perimetre=',perimetre
        print*,' .OR.  nbpp=',nbpp,' > maxnbp=',maxnbp
        print*,' .OR.  in=',in
        print*,'  nb=',nb
      endif

100   continue
      if(dim.eq.2)then
        call mov2to(ptdraw(1),ptdraw(2))
        call lin2to(pt(1),pt(2))
        nbp=nbp+1 
      else
c       on repasse  dans les coordonnees generales  pour generer
        ptt(3)=0.
        do k=1,2
          ptt(k)=pt(k)
        enddo
        call prmp1(matp1,ptt)   
        nbp=nbp+1         ! met les coordonnees en tableau
        do k=1,3
          xyz(k,nbp)=ptt(k)
        enddo
      endif

c      print*,'perimetre=',perimetre,' |diff|=',ldiff,' longv=',longv
c     +      ,' nb=',nb,' coef=',coef,' nbp=',nbp

c     recherche de l'arete de sortie et du point de sortie
      do k=1,2
        p0(k)=pt(k)    ! coordonnees locales
      enddo
      if(in)then   ! si on etait encore dedant
        out=0
      else
c       recherche de l'arete par laquelle on est sortie        
        do k=1,2
          p01(k)=p1(k)-p0(k)
          p02(k)=p2(k)-p0(k)
          p03(k)=p3(k)-p0(k)
        enddo
        s1=p02(1)*p03(2)-p03(1)*p02(2)
        s2=p03(1)*p01(2)-p01(1)*p03(2)
        out=2
        if(s2.lt.s1)then
          out=3
          s1=s2
        endif
        s3=p01(1)*p02(2)-p02(1)*p01(2)
        if(s3.lt.s1)out=1
      endif
      end
