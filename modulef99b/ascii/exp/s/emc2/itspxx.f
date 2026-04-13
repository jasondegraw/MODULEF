      subroutine itspxx(pp,cc1,cc2,nbpt,iad1,iad2,gen)
      real pp(0:5,16),cc1(0:5),cc2(0:5)
      integer nbpt,iad1,iad2,gen
c
c      pp = tableau des points d'intersections de cc1 avec cc2
c           (au moins un des deux est une spline)
c      nbpt = nombre de points d'intersections
c      gen =0  on genere directement les splines crees par sect
c           =1 on ne calcule que les point d'intersections
c
      include 'ext_flisp.ins'
      include 'emc2_commons.ins'
c
      external testpx,alloc
      logical testpx
      integer alloc
 
      integer pt,i,j,k,n,iadsp
      real c1(0:5),c2(0:5),p1(0:3),p2(0:3),res(0:5,2),ss(0:5)
      real ccc(0:4),ccc1(0:4),teste(0:5)
      real densit,xsp(0:mxpdef),ysp(0:mxpdef)
      integer ad1,ad2
      integer nbgen1,tgen1(1:mxpdef)
      integer nbgen2,tgen2(1:mxpdef)
      real xgen1(maxgen),ygen1(maxgen)
      integer flag1(maxgen)
c      logical close1,close2
      real xgen2(maxgen),ygen2(maxgen)
      integer flag2(maxgen),n2
c     nuref des points d'intersection
      integer nurfi1(2,maxgen),nurfi2(2,maxgen)
 
      do 1 i=1,16
        pp(0,i)=vide
1     continue
      nbpt=0
      if(cc1(0).eq.vide.or.cc2(0).eq.vide)then
        return
      endif
      if(cc1(0).ne.spline)then
c       c1 sera toujours une spline
        ad1=iad2
        ad2=iad1
        do 999 i=0,5
           c1(i)=cc2(i)
           c2(i)=cc1(i)
999     continue
      else
        ad1=iad1
        ad2=iad2
        do 998 i=0,5
           c1(i)=cc1(i)
           c2(i)=cc2(i)
998     continue
      endif
      do 9997 i=0,5
        teste(i)=c2(i)
9997  continue
 
c     on approxime toujours c1 par une suite de segments
      pt=c1(2)
      n=0
2     continue
      if(pt.ne.nil)then
        n=n+1
        if(n.le.mxpdef)then
          xsp(n)=bd(1,car(pt))
          ysp(n)=bd(2,car(pt))
          pt=cdr(pt)
          goto 2
        endif
      endif
      densit=1.
c      print*,'c1 a',n,' points de controle'
cx      if(xsp(1).eq.xsp(n).and.ysp(1).eq.ysp(n))then
cxc        print*,'c1 est fermee'
cx        close1=.true.
cx      else
cxc        print*,'c1 est ouverte'
cx        close1=.false.
cx      endif
      call genspl(xsp,ysp,n,eps,densit,xgen1,ygen1,maxgen
     +                                     ,nbgen1,tgen1)
      tgen1(n+1)=nbgen1
 
      n2=0
      nbgen2=2
      if(c2(0).eq.spline)then
c       on aproxime c2 par une suite de segments
        pt=c2(2)
3       continue
        if(pt.ne.nil)then
          n2=n2+1
          if(n2.le.mxpdef)then
            xsp(n2)=bd(1,car(pt))
            ysp(n2)=bd(2,car(pt))
            pt=cdr(pt)
            goto 3
          endif
        endif
        densit=1.
c        print*,'c2 a',n2,' points de controls'
cx        if(xsp(1).eq.xsp(n2).and.ysp(1).eq.ysp(n2))then
cxc          print*,'c2 est fermee'
cx          close2=.true.
cx        else
cxc          print*,'c2 est ouverte'
cx          close2=.false.
cx        endif
        call genspl(xsp,ysp,n2,eps,densit,xgen2,ygen2,maxgen
     +                                     ,nbgen2,tgen2)
        tgen2(n+1)=nbgen2
      endif
 
c     on considere qu'une spline est une suite de nbgen segments
c     on coupe touts les segments de la spline c1 par c2
      if(c2(0).eq.segmen)then
c       on fait la droite support dans ccc
        p1(0)=0.
        p1(1)=c2(1)
        p1(2)=c2(2)
        p2(0)=0.
        p2(1)=c2(3)
        p2(2)=c2(4)
        call drp1p2(ccc,p1,p2)
      elseif(c2(0).eq.arc)then
c       on fait le cercle support dans ccc
        ccc(0)=sqrt((c2(1)-c2(3))**2 + (c2(2)-c2(4))**2)
        ccc(1)=c2(1)
        ccc(2)=c2(2)
      elseif(c2(0).eq.droite)then
c       on met c2 dans ccc
        ccc(0)=c2(0)
        ccc(1)=c2(1)
        ccc(2)=c2(2)
        ccc(3)=c2(3)
      elseif(c2(0).ge.point)then
c       on met c2 dans ccc
        ccc(0)=c2(0)
        ccc(1)=c2(1)
        ccc(2)=c2(2)
        ccc(3)=c2(3)
      elseif(c2(0).eq.spline)then
        call scrtch('INTERSECTION SPLINE/SPLINE,'
     +           // '      KEEP VERY COOL ..........'
     +           // '   REGARDE LA BEBETE QUI BOUGE...')
      else
        call scrtch('ITSPXX: TYPE INCONNU')
        print*,'ITSPXX: TYPE INCONNU',c2(0)
        return
      endif
 
c      print*,'itspxx:nbgen1=',nbgen1
      do 13 i=1,maxgen
        flag1(i)=0
        flag2(i)=0
13    continue
      do 10 i=1,nbgen1-1
c       on coupe touts les segments de la spline c1 par ccc support de c
c       ccc1 : droite support des segments aproximants la spline c1
        p1(0)=point
        p1(1)=xgen1(i)
        p1(2)=ygen1(i)
        p2(0)=point
        p2(1)=xgen1(i+1)
        p2(2)=ygen1(i+1)
        ss(0)=segmen
        ss(1)=p1(1)
        ss(2)=p1(2)
        ss(3)=p2(1)
        ss(4)=p2(2)
        call drp1p2(ccc1,p1,p2)
        if(c2(0).eq.spline)then
c         on dessine la 1ere spline pour faire passer le temps a l'utili
          call thick(epais)
          call mov2to(ss(1),ss(2))
          call lin2to(ss(3),ss(4))
          call thick(mince)
        endif
        do 12 k=1,nbgen2-1
          if(c2(0).eq.spline)then
            p1(0)=0.
            p1(1)=xgen2(k)
            p1(2)=ygen2(k)
            p2(0)=0.
            p2(1)=xgen2(k+1)
            p2(2)=ygen2(k+1)
            call drp1p2(ccc,p1,p2)
            teste(0)=segmen
            teste(1)=p1(1)
            teste(2)=p1(2)
            teste(3)=p2(1)
            teste(4)=p2(2)
          endif
          if(ccc(0).eq.point)then
            call pjp1d(res,ccc,ccc1,0.)
c           2ieme solution vide (il n'y en n'a qu'une)
            res(0,2)=vide
          else
            call itc1c2(res,ccc1,ccc)
          endif
          do 11 j=1,2
c            print*,'itspxx:res(0,j)=',res(0,j),' x,y=',res(1,j),res(2,j
            if(res(0,j).ne.vide)then
              if(testpx(res(0,j),ss).and.testpx(res(0,j),teste))then
                if(nbpt.lt.16)then
                  if(    nbpt.lt.1
     +               .or.(nbpt.ge.1.and.(    pp(1,nbpt).ne.res(1,j)
     +                                   .or.pp(2,nbpt).ne.res(2,j)
     +                                  )
     +                   )
     +              )then
c                    print*,'itspxx: res dans c2 et ss, on l''empile'
                    nbpt=nbpt+1
                    pp(0,nbpt)=point
                    pp(1,nbpt)=res(1,j)
                    pp(2,nbpt)=res(2,j)
c                   flag1 pointe sur le point d'intersection
                    flag1(i)=nbpt
                    nurfi1(gauche,i)=nuref(gauche,ad2)
                    nurfi1(droit,i) =nuref(gauche,ad2)
                    if(c2(0).eq.spline)then
c                     flag2 pointe sur le point d'intersection
                      flag2(k)=nbpt
                      nurfi2(gauche,k)=nuref(gauche,ad2)
                      nurfi2(droit,k) =nuref(gauche,ad2)
                    endif
                  endif
                else
                  call scrtch('ITSPXX:OVERFLOW DES POINTS'
     +                     // ' D''INTERSECTIONS (nombre>16)')
                endif
              endif
            endif
11        continue
12      continue
10    continue
 
c      print*,'itspxx: nbpt=',nbpt
      do 888 i=1,nbpt
c        print*,'type=',pp(0,i),' x,y=',pp(1,i),pp(2,i)
888   continue
 
c     teste si on demande de decouper les splines
      if(gen.ne.0)return
c     fabrication des morceaux de spline pour c1
      if(nbpt.eq.0)then
        return
      endif
      pt=c1(2)
      i=0
      iadsp=alloc()
      bd(0,iadsp)=spline
      bd(2,iadsp)=nil
      raison(iadsp)=raison(ad1)
      nuref(gauche,iadsp)=nuref(gauche,ad1)
      nuref(droit,iadsp) =nuref(gauche,ad1)
100   continue
      if(pt.ne.nil)then
        i=i+1
        bd(2,iadsp)=cons(car(pt),int(bd(2,iadsp)))
c       on regarde si entre tgen1(i) et tgen1(i+1) il y a une intersecti
        do 101 j=tgen1(i),tgen1(i+1)
          if(flag1(j).ne.0)then
c            print*,'intersection apres le',i,' iem point de control'
c            print*,'tgen1(',i,')=',tgen1(i)
c     +       ,' tgen1(',i+1,')=',tgen1(i+1),' flag1(',j,')=',flag1(j)
            k=alloc()
            bd(0,k)=point
            bd(1,k)=pp(1,flag1(j))
            bd(2,k)=pp(2,flag1(j))
c            print*,'on alloue un point en:',k,' x,y=',bd(1,k),bd(2,k)
            bd(2,iadsp)=cons(k,int(bd(2,iadsp)))
            bd(1,iadsp)=length(int(bd(2,iadsp)))
            nuref1(gauche,iadsp)=nurfi1(gauche,j)
            nuref2(gauche,iadsp)=nurfi1(gauche,j)
            nuref1(droit,iadsp)=nurfi1(droit,j)
            nuref2(droit,iadsp)=nurfi1(droit,j)
            nbnode(iadsp)=nbnode(ad1)
     +             *( float(length(int(bd(2,iadsp))))
     +                /float(length(int(bd(2,ad1)))))
            call degen(iadsp)
            call drawad(iadsp,0)
c           preparation de la suivante
            iadsp=alloc()
            bd(0,iadsp)=spline
            bd(2,iadsp)=cons(k,nil)
            raison(iadsp)=raison(ad1)
            nuref(gauche,iadsp)=nuref(gauche,ad1)
            nuref(droit,iadsp) =nuref(droit,ad1)
          endif
101     continue
        pt=cdr(pt)
        goto 100
      endif
 
c     fabrication des morceaux de spline pour c2
      if(c2(0).ne.spline)then
        return
      endif
      pt=c2(2)
      i=0
      iadsp=alloc()
      bd(0,iadsp)=spline
      bd(2,iadsp)=nil
      raison(iadsp)=raison(ad2)
      nuref(gauche,iadsp)=nuref(gauche,ad2)
      nuref(droit,iadsp)=nuref(droit,ad2)
102   continue
      if(pt.ne.nil)then
        i=i+1
        bd(2,iadsp)=cons(car(pt),int(bd(2,iadsp)))
c       on regarde si entre tgen2(i) et tgen2(i+1) il y a une intersecti
        do 103 j=tgen2(i),tgen2(i+1)
          if(flag2(j).ne.0)then
c            print*,'intersection apres le',i,' iem point de control'
c            print*,'tgen2(',i,')=',tgen2(i)
c     +       ,' tgen2(',i+1,')=',tgen2(i+1),' flag2(',j,')=',flag2(j)
            k=alloc()
            bd(0,k)=point
            bd(1,k)=pp(1,flag2(j))
            bd(2,k)=pp(2,flag2(j))
c            print*,'on alloue un point en:',k,' x,y=',bd(1,k),bd(2,k)
            bd(2,iadsp)=cons(k,int(bd(2,iadsp)))
            bd(1,iadsp)=length(int(bd(2,iadsp)))
            nuref1(gauche,iadsp)=nurfi2(gauche,j)
            nuref2(gauche,iadsp)=nurfi2(gauche,j)
            nuref1(droit,iadsp)=nurfi2(droit,j)
            nuref2(droit,iadsp)=nurfi2(droit,j)
            nbnode(iadsp)=nbnode(ad2)
     +             *( float(length(int(bd(2,iadsp))))
     +                /float(length(int(bd(2,ad2)))))
            call degen(iadsp)
            call drawad(iadsp,0)
c           preparation de la suivante
            iadsp=alloc()
            bd(0,iadsp)=spline
            bd(2,iadsp)=cons(k,nil)
            raison(iadsp)=raison(ad2)
            nuref(gauche,iadsp)=nuref(gauche,ad2)
            nuref(droit,iadsp) =nuref(droit,ad2)
          endif
103     continue
        pt=cdr(pt)
        goto 102
      endif
      end
