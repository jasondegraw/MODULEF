      subroutine gen_fonc(dimm,pto,nbs,nbe  
     + ,typ,som,flg,coord,count,status,adrcor
     + ,vois,refe,reff,refs)
      integer nbs,nbe,dimm,pto,status
      integer typ(nbe),som(4,nbe),count(nbs),flg(nbe),adrcor
      integer vois(4,nbe),refe(nbe),reff(2,nbe),refs(nbs)
      real coord(dimm,nbs)
      include 'td2d.ins'
      include 'bds.ins'
      include 'lgparam.ins'
      external lgqnu
      real lgqnu
c     adrcor = adresse des coordonnees dans le super tableau
c                ( sorte de pointeur sur le tableau des coordonnees )
c=====================================================================
      integer i,j,is,k,l,lgstat,nbu,nbv
      character*256 buf,nameq(3),para(2,3)
      integer lnameq(3),lpara(2,3),deb(3)
      integer mxmem,mxgen
      parameter(mxmem=128)
      parameter(mxgen=1024)
      integer nuetiqq,admem,adgen
      
      integer ns,hcod,nhcod,arets,start
      
      character*131 surfa(0:48)
      character*131 curv(0:45)
               
      data surfa(0)/'c  '/
      data surfa(1)/'      integer cartesienne,spherique,cylindrique'/
      data surfa(2)
     +    /'      parameter(cartesienne=1,spherique=2,cylindrique=3)'/
      data surfa(3)/'      integer typ,dim,nu,nv,i,j,indx'/
      data surfa(4)/'      real minu,maxu,stepu,vec(3),v1,v2,v3'/
      data surfa(5)/'      real minv,maxv,stepv'/
      data surfa(6)/'   '/
      data surfa(7)/'   '/
      data surfa(8)/'   '/
      data surfa(9)/'c      real u,v'/
      data surfa(10)/'c      dim=3'/
      data surfa(11)/'c      typ=cartesienne'/
      data surfa(12)/'c      minu=0.'/
      data surfa(13)/'c      maxu=4.'/
      data surfa(14)/'c      stepu=maxu/10.'/
      data surfa(15)/'c      minv=0.'/
      data surfa(16)/'c      maxv=4.'/
      data surfa(17)/'c      stepv=maxv/10.'/
      data surfa(18)/'      nu=abs(maxu-minu)/abs(stepu)+1'/
      data surfa(19)/'      nv=abs(maxv-minv)/abs(stepv)+1'/
      data surfa(20)/'c      u=minu'/
      data surfa(21)/'      indx=0;print*,nu,nv'/
      data surfa(22)/'      do 1 i=1,nu'/
      data surfa(23)/'c        v=minv'/
      data surfa(24)/'        do 2 j=1,nv'/
      data surfa(25)/'c          v1=u'/
      data surfa(26)/'c          v2=v'/
      data surfa(27)/'c          v3=u+v'/
      data surfa(28)/'           indx=indx+1'/
      data surfa(29)/'          if(typ.eq.spherique)then'/
      data surfa(30)/'           vec(1)=v1*cos(v3)*cos(v2)'/
      data surfa(31)/'           vec(2)=v1*cos(v3)*sin(v2)'/
      data surfa(32)/'           vec(3)=v1*sin(v3)'/
      data surfa(33)/'          elseif(typ.eq.cylindrique)then'/
      data surfa(34)/'           vec(1)=v1*cos(v2)'/
      data surfa(35)/'           vec(2)=v1*sin(v2)'/
      data surfa(36)/'           vec(3)=v3'/
      data surfa(37)/'          else'/
      data surfa(38)/'           vec(1)=v1'/
      data surfa(39)/'           vec(2)=v2'/
      data surfa(40)/'           vec(3)=v3'/
      data surfa(41)/'          endif'/
      data surfa(42)/'c         fortran(''genf'',dim,indx,vec,adcoor)'/
      data surfa(43)/'c          v=v+stepv'/
      data surfa(44)/'2       continue'/
      data surfa(45)/'c        u=u+stepu'/
      data surfa(46)/'1     continue'/
      data surfa(47)/'      end '/
      data surfa(48)/'      run '/
               
      data curv(0)/'c   '/
      data curv(1)/'      integer cartesienne,spherique,cylindrique'/
      data curv(2)
     +    /'      parameter(cartesienne=1,spherique=2,cylindrique=3)'/
      data curv(3)/'      integer typ,dim,nu,i'/
      data curv(4)/'      real minu,maxu,stepu,vec(3),v1,v2,v3'/
      data curv(5)/'   '/
      data curv(6)/'   '/
      data curv(7)/'   '/
      data curv(8)/'   '/
      data curv(9)/'   '/
      data curv(10)/'c      real u'/
      data curv(11)/'c      dim=2'/
      data curv(12)/'c      typ=cartesienne'/
      data curv(13)/'c      minu=0.'/
      data curv(14)/'c      maxu=4.'/
      data curv(15)/'c      stepu=maxu/20.'/
      data curv(16)/'      nu=abs(maxu-minu)/abs(stepu)+1'/
      data curv(17)/'c      u=minu'/
      data curv(18)/'      do 1 i=1,nu'/
      data curv(19)/'c        v1=  '/
      data curv(20)/'c        v2=  '/
      data curv(21)/'c        v3=  '/
      data curv(22)/'        if(typ.eq.spherique)then'/
      data curv(23)/'          if(dim.eq.2)then'/
      data curv(24)/'            vec(1)=v1*cos(v2)'/
      data curv(25)/'            vec(2)=v1*sin(v2)'/
      data curv(26)/'            vec(3)=0.'/
      data curv(27)/'          else'/
      data curv(28)/'            vec(1)=v1*cos(v3)*cos(v2)'/
      data curv(29)/'            vec(2)=v1*cos(v3)*sin(v2)'/
      data curv(30)/'            vec(3)=v1*sin(v3)'/
      data curv(31)/'          endif'/
      data curv(32)/'        elseif(typ.eq.cylindrique)then'/
      data curv(33)/'          vec(1)=v1*cos(v2)'/
      data curv(34)/'          vec(2)=v1*sin(v2)'/
      data curv(35)/'          vec(3)=v3'/
      data curv(36)/'        else'/
      data curv(37)/'          vec(1)=v1'/
      data curv(38)/'          vec(2)=v2'/
      data curv(39)/'          vec(3)=v3'/
      data curv(40)/'        endif'/
      data curv(41)/'c        fortran(''genf'',dim,i,vec,adcoor)'/
      data curv(42)/'c        u=u+stepu'/
      data curv(43)/'1     continue'/
      data curv(44)/'      end '/
      data curv(45)/'      run '/

c      print*,'nbs=',nbs,' nbe=',nbe,' dim=',dimm
      status=ok
      do k=1,dimm
c        if(lequa(k).gt.0)then
c          print*,'Equation ',k,' ="',equa(k)(1:lequa(k)),'"'
c        else
c          print*,'Equation ',k,' lequa=',lequa(k)
c        endif
        i=index(equa(k)(1:lequa(k)),'(') 
        j=index(equa(k)(1:lequa(k)),')') 
        if(i.eq.0.or.j.eq.0)then
          write(buf,'(a,i1)')'ERREUR syntaxe equation ',k               #FR
c         write(buf,'(a,i1)')'ERREUR syntaxe equation ',k               #GB
          call instxt(outfil,buf)
          call instxt(outfil,'Il manque ( ou )')                        #FR
c         call instxt(outfil,' ( or ) are missing')                     #GB
          call afftxt(outfil)
          status=1
          return
        endif
        l=index(equa(k)(1:lequa(k)),',') 
        if(index(equa(k)(1:lequa(k)),';').eq.0)then
          lequa(k)=lequa(k)+1
          equa(k)(lequa(k):lequa(k))=';'
        endif
        deb(k)=index(equa(k)(1:lequa(k)),'=') +1
        nameq(k)=equa(k)(1:i-1) ! nom de la fonction k 
        lnameq(k)=i-1
c        print*,'nom fonction ',k,' = "',nameq(k)(1:lnameq(k)),'"'
        if(choixf.eq.courbe_fonc)then
          para(1,k)=equa(k)(i+1:j-1)
          lpara(1,k)=j-i-1
c          print*,'parametre de la fonction',k,' ="'
c     +        ,para(1,k)(1:lpara(1,k)),'"'
        else   ! surfaces 
          if(l.eq.0)then
            write(buf,'(a,i1)')'ERREUR syntaxe equation ',k             #FR
            call instxt(outfil,buf)
            call instxt(outfil,'Il faut 2 parametres')                  #FR
c           call instxt(outfil,'we need 2 parameters')                  #GB
            call afftxt(outfil)
            print*,'GEN_FONC:',buf
            print*,'GEN_FONC:Il faut 2 parametres'
            status=1
            return
          endif
          para(1,k)=equa(k)(i+1:l-1)
          lpara(1,k)=l-i-1
c          print*,'parametre 1 de la fonction',k,' ="'
c     +        ,para(1,k)(1:lpara(1,k)),'"'
          para(2,k)=equa(k)(l+1:j-1)
          lpara(2,k)=j-l-1
c          print*,'parametre 2 de la fonction',k,' ="'
c     +        ,para(2,k)(1:lpara(2,k)),'"'
        endif

c        print*,'corps de la fonction',k,' = "'
c     +        ,equa(k)(deb(k):lequa(k)),'"'
        if(choixf.eq.courbe_fonc)then
          write(curv(19+k-1),'(a,i1,a,a)')
     +       '        v',k,'=',equa(k)(deb(k):lequa(k))
        else
          write(surfa(25+k-1),'(a,i1,a,a)')
     +       '        v',k,'=',equa(k)(deb(k):lequa(k))
        endif
      enddo
c      do k=1,2
c         print*,'Min=',minp(k),' Max=',maxp(k),' Step=',stepp(k)
c      enddo
c     verification que l'on utilise les memes parametres
      if(choixf.eq.courbe_fonc)then
        do k=2,dimm
          if(para(1,1)(1:lpara(1,1)).ne.para(1,k)(1:lpara(1,k)))then
            call instxt(outfil,
     +      'ERREUR: Parametres differents en x et y')                  #FR
c    +      'ERREUR: Parameters are different in x and y')              #GB
            call afftxt(outfil)
            call dring
            status=1
            return
          endif
        enddo
      else
        do k=2,dimm
          do j=1,2
            if(para(j,1)(1:lpara(j,1)).ne.para(j,k)(1:lpara(j,k)))then
              call instxt(outfil,
     +        'ERREUR: Parametres differents en x y et z')              #FR
c    +        'ERREUR: Parameters are different in x y and z')          #GB
              call afftxt(outfil)
              call dring
              status=1
              return
            endif
          enddo
        enddo
      endif
       
      if(dimm.eq.2)then
        write(curv(21),'(a)')'         vec(3)=0. '
      endif
      if(choixf.eq.courbe_fonc)then
        write(curv(10),'(2a)')'      real ',para(1,1)(1:lpara(1,1))
        write(curv(11),'(a,i1)')'      dim=',dimm
        if(typf.eq.cartesienne_fonc)then
          write(curv(12),'(a)')'      typ=cartesienne'
        elseif(typf.eq.spherique_fonc)then
          write(curv(12),'(a)')'      typ=spherique'
        elseif(typf.eq.cylindrique_fonc)then
          write(curv(12),'(a)')'      typ=cylindrique'
        endif
        write(curv(13),'(A,1P,G15.8)')'      minu=',minp(1)
        write(curv(14),'(A,1P,G15.8)')'      maxu=',maxp(1)
        write(curv(15),'(A,1P,G15.8)')'      stepu=',stepp(1)
        write(curv(17),'(3a)')'      ',para(1,1)(1:lpara(1,1)),'=minu'
        write(curv(41),'(a,i8,a)')
     +         '       fortran(''genf'',dim,i,vec,',adrcor,')'
        write(curv(42),'(5a)')'        ',para(1,1)(1:lpara(1,1)),'='
     +           ,para(1,1)(1:lpara(1,1)),'+stepu'
      else
c       surface
        write(surfa(9),'(4a)')'      real ',para(1,1)(1:lpara(1,1))
     +                                ,',',para(2,1)(1:lpara(2,1))
        write(surfa(10),'(a)')'      dim=3'
        if(typf.eq.cartesienne_fonc)then
          write(surfa(11),'(a)')'      typ=cartesienne'
        elseif(typf.eq.spherique_fonc)then
          write(surfa(11),'(a)')'      typ=spherique'
        elseif(typf.eq.cylindrique_fonc)then
          write(surfa(11),'(a)')'      typ=cylindrique'
        endif
        write(surfa(12),'(A,1P,G15.8)')'      minu=',minp(1)
        write(surfa(13),'(A,1P,G15.8)')'      maxu=',maxp(1)
        write(surfa(14),'(A,1P,G15.8)')'      stepu=',stepp(1)
        write(surfa(15),'(A,1P,G15.8)')'      minv=',minp(2)
        write(surfa(16),'(A,1P,G15.8)')'      maxv=',maxp(2)
        write(surfa(17),'(A,1P,G15.8)')'      stepv=',stepp(2)
        write(surfa(20),'(3A)')'      ',para(1,1)(1:lpara(1,1)),'=minu'
       write(surfa(23),'(3A)')'        ',para(2,1)(1:lpara(2,1)),'=minv'
        write(surfa(42),'(A,I8,A)')
     +         '       fortran(''genf'',dim,indx,vec,',adrcor,')'
        write(surfa(43),'(5A)')'          ',para(2,1)(1:lpara(2,1)),'='
     +           ,para(2,1)(1:lpara(2,1)),'+stepv'
        write(surfa(45),'(5A)')'        ',para(1,1)(1:lpara(1,1)),'='
     +           ,para(1,1)(1:lpara(1,1)),'+stepu'
      endif

      lgstat=ok
c     memoire pour code genere
      call aldyalc(m,mxgen,adgen,'gen_fonc adgen')
c     memoire pour les variables
      call aldyalc(m,mxmem,admem,'gen_fonc admem')
c     taille memoire utilisee
      m(admem)=1
c     adresse premiere instruction
      m(adgen)=0
c     taille du code genere
      m(adgen+1)=2
      nuetiqq=-1
      if(choixf.eq.courbe_fonc)then
        do i=0,45
c          print*,i,'GEN_FONC:COURBE:',curv(i)
          call zgcomp(m(adgen),mxgen,m(admem),xm(admem),dm(admem/2+1)
     +          ,mxmem,nuetiqq,curv(i))
          nuetiqq=0
        enddo
        start=0
        call zgrun(m(adgen),m(adgen+1)
     +              ,m(admem),xm(admem),dm(admem/2+1),mxmem,start)
        do i=1,nbe
          som(1,i)=i
          som(2,i)=i+1
          som(3,i)=0
          som(4,i)=0
          typ(i)=segment
          flg(i)=-1
          vois(1,i)=0
          vois(2,i)=0
          vois(3,i)=0
          vois(4,i)=0
          refe(i)=0
          do k=1,2
            reff(k,i)=0
          enddo
        enddo
        do i=1,nbs
          refs(i)=0
        enddo
      else  !surfaces 
        do i=0,48
c          print*,i,'GEN_FONC:SURFACE:',surfa(i)
          call zgcomp(m(adgen),mxgen,m(admem),xm(admem),dm(admem/2+1)
     +          ,mxmem,nuetiqq,surfa(i))
          nuetiqq=0
        enddo
        start=0
        call zgrun(m(adgen),m(adgen+1)
     +              ,m(admem),xm(admem),dm(admem/2+1),mxmem,start)
        nbu=abs(maxp(1)-minp(1))/abs(stepp(1))+1
        nbv=abs(maxp(2)-minp(2))/abs(stepp(2))+1
        print*,'GEN_FONC  nbu=',nbu,' nbv=',nbv
        is=0
        do i=1,nbu-1
          do j=1,nbv-1
            is=is+1
            typ(is)=triangle
            som(1,is)=(i-1)*nbv+j
            som(2,is)=(i-1)*nbv+j+1
            som(3,is)=i*nbv+j+1
            som(4,is)=0
            vois(4,is)=0
            flg(is)=-1
            refe(is)=0
            do k=1,2
              reff(k,is)=0
            enddo
            is=is+1
            typ(is)=triangle
            som(1,is)=(i-1)*nbv+j
            som(2,is)=i*nbv+j+1
            som(3,is)=i*nbv+j
            som(4,is)=0
            vois(4,is)=0
            flg(is)=-1
            refe(is)=0
            do k=1,2
              reff(k,is)=0
            enddo
          enddo
        enddo
        do i=1,nbs
          refs(i)=0
        enddo
c        print*,'nb elm=',is
c       creation des voisinages
        nhcod=nbeobj(pto)
        hcod=0
        arets=0
        ns=3
        call aldyalc(m,nhcod,hcod,'gen_fonc hcod')       ! hcode 
        if(hcod.le.0)then
          call instxt(outfil,'GEN_FONC:ERREUR D''ALLOCATION HCOD')      #FR
          call instxt(outfil,'  Pas de voisinage de calcule')           #FR
c         call instxt(outfil,'GEN_FONC:ALLOCATING ERROR  HCOD')         #GB
c         call instxt(outfil,'  No computing neighbouring')             #GB
          call afftxt(outfil)
          do i=1,(nbu-1)*(nbv-1)
            do k=1,ns
              vois(k,i)=0
            enddo
          enddo
          goto 20000
        endif  
        call aldyalc(m,ns*nbeobj(pto),arets,'gen_fonc arets')
        if(arets.le.0)then
          call aldydl(m,hcod)
          call instxt(outfil,'GEN_FONC:ERREUR D''ALLOCATION ARETS')     #FR
          call instxt(outfil,'  Pas de voisinage de calcule')           #FR
c         call instxt(outfil,'GEN_FONC:ALLOCATOR ERROR   ARETS')        #GB
c         call instxt(outfil,'  No computing neighbouring')             #GB
          call afftxt(outfil)
          do i=1,(nbu-1)*(nbv-1)
            do k=1,ns
              vois(k,i)=0
            enddo
          enddo
          goto 20000
        endif
        call qnu_voisins(ns,nbeobj(pto),typ,som,vois,refe
     +                  ,nhcod,m(hcod),m(arets)
     +                  ,coord,nbsobj(pto),dimm)
        call aldydl(m,hcod)
        call aldydl(m,arets)
20000   continue
      endif
      call aldydl(m,adgen)
      call aldydl(m,admem)
      do i=1,nbs
        do k=1,dimm
          extrem(1,k,pto)=min(extrem(1,k,pto),coord(k,i) )
          extrem(2,k,pto)=max(extrem(2,k,pto),coord(k,i) )
        enddo
      enddo
      end
