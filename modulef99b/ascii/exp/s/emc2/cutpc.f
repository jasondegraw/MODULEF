      subroutine cutpc(pp,ad,cc,rais,nurf,nurf1,nurf2,nbnd)
      real pp(0:5),cc(0:5),rais
      integer ad,nurf(2),nurf1(2),nurf2(2),nbnd
c
c     coupe l'element d'adresse ad dans la bd a la projection de pp
c     sur l'element. on modifie l'element d'adrese ad dans la bd,
c     et l'element creer en plus est mis dans cc
c     rais,nurf,nurf1,nurf2,nbnd valent raison(ad),nuref(*,ad),nuref1(*,
c                                       nuref2(*,ad),ndnode(ad)
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external testpx,alloc,dtp1xx
      logical testpx
      integer alloc
      real dtp1xx
 
      real dd(0:3),pp1(0:3),pp2(0:3),dx,dy,ang,ang1,ang2,rap,deno
      real ddd,dmin,long,densit,ss(0:4)
      integer pt,i,iadr,n
      integer nbgen,nupred,nproch,nnn,libre,tgen(1:mxpdef)
      real xgen(maxgen),ygen(maxgen),xsp(0:mxpdef),ysp(0:mxpdef)
 
      external atang2
      real atang2
c
      if(pp(0).ne.point)then
        cc(0)=vide
        return
      elseif(bd(0,ad).ge.point.or.bd(0,ad).eq.droite)then
        cc(0)=vide
        return
      elseif(bd(0,ad).eq.arc)then
        if(.not.testpx(pp,bd(0,ad)))then
c         on n'est pas dans l'angle
          cc(0)=vide
          return
        endif
c       l'arc cree aura le meme centre
        cc(0)=arc
        cc(1)=bd(1,ad)
        cc(2)=bd(2,ad)
        dx=bd(3,ad)-bd(1,ad)
        dy=bd(4,ad)-bd(2,ad)
        ang1=atang2(pp(2)-bd(2,ad),pp(1)-bd(1,ad))
        ang2=atang2(bd(4,ad)-bd(2,ad),bd(3,ad)-bd(1,ad))
        if(bd(5,ad).lt.0.)then
          ang= ang1-ang2
          if(ang.gt.0.)ang=ang-2.*pi
        else
          ang=ang1-ang2
          if(ang.lt.0.)ang=ang+2.*pi
        endif
        cc(5)= bd(5,ad)-ang
        bd(5,ad)=ang
        cc(3)=bd(1,ad)+dx*cos(ang)-dy*sin(ang)
        cc(4)=bd(2,ad)+dx*sin(ang)+dy*cos(ang)
        if(abs(bd(5,ad)).eq.0.)then
          call scrtch('ARC D''ANGLE NUL')
          bd(0,ad)=vide
          rap=1.
        else
          rap=cc(5)/bd(5,ad)
        endif
      elseif(bd(0,ad).eq.segmen)then
        if(.not.testpx(pp,bd(0,ad)))then
c         la projection de pp n'est pas sur le segment
          cc(0)=vide
          return
        endif
        pp1(0)=point
        pp1(1)=bd(1,ad)
        pp1(2)=bd(2,ad)
        pp2(0)=point
        pp2(1)=bd(3,ad)
        pp2(2)=bd(4,ad)
        call drp1p2(dd,pp1,pp2)
        call pjp1d(cc,pp,dd,0.)
        cc(0)=segmen
        cc(3)=bd(3,ad)
        cc(4)=bd(4,ad)
        bd(3,ad)=cc(1)
        bd(4,ad)=cc(2)
        deno=((bd(3,ad)-bd(1,ad))**2+(bd(4,ad)-bd(2,ad))**2)
        if(abs(deno).eq.0.)then
          call scrtch('SEGMENT DE LONGUEUR NULLE')
          bd(0,ad)=vide
          rap=1.
        else
          rap=((cc(3)-cc(1))**2+(cc(4)-cc(2))**2)/deno
        endif
      elseif(bd(0,ad).eq.spline)then
        if(.not.testpx(pp,bd(0,ad)).or.bd(1,ad).eq.1.)then
c         pp n'est pas sur la spline
          cc(0)=vide
          return
        endif
        bd(1,ad)=length(int(bd(2,ad)))
        pt=bd(2,ad)
        n=0
3       continue
        if(pt.ne.nil)then
          n=n+1
          if(n.le.mxpdef)then
            xsp(n)=bd(1,car(pt))
            ysp(n)=bd(2,car(pt))
c           on en profite pour tester si pp est un point de control
            if(pp(1).eq.xsp(n).and.pp(2).eq.ysp(n))then
              if(n.eq.1.or.n.eq.bd(1,ad))then
c               couper une spline par ses extremitees on ne fait rien
                cc(0)=vide
                return
              endif
c       print*,'section d"une spline par l"un de ses points de control'
              cc(0)=spline
              cc(2)=cons(car(pt),cdr(pt))
              cdr(pt)=nil
              rap=bd(2,ad)/n
              cc(1)   =length(int(cc(2)))
              bd(1,ad)=length(int(bd(2,ad)))
              goto 9876
            endif
            pt=cdr(pt)
            goto 3
          endif
        endif
        densit=1.
        call genspl(xsp,ysp,n,eps,densit,xgen,ygen,maxgen
     +                                     ,nbgen,tgen)
c       recherche du segment de la spline le plus proche de pp
        dmin=infini
        long=0.
        deno=0.
        nproch=0
        do 1 i=1,nbgen-1
          long=long
     +          +sqrt((xgen(i)-xgen(i+1))**2+(ygen(i)-ygen(i+1))**2)
          ss(0)=segmen
          ss(1)=xgen(i)
          ss(2)=ygen(i)
          ss(3)=xgen(i+1)
          ss(4)=ygen(i+1)
          ddd=dtp1xx(pp,ss)
          if(ddd.le.dmin)then
            if(ddd.eq.dmin)then
c             on teste si on a une extremitee, dans ce cas on choisi
c              ce qui n'est pas une extremitee
              if(i.ne.1.and.i.ne.nbgen)then
                nproch=i
                deno=long
              endif
            else
              nproch=i
              deno=long
            endif
            dmin=ddd
          endif
1       continue
        if(nproch.ne.1.and.nproch.ne.nbgen)then
c         recherche du numero du point de control precedant
          do 2 i=1,n
            if(tgen(i).le.nproch)then
              nupred=i
            endif
2         continue
c         recherche de l'adresse de ce point de control
          pt=bd(2,ad)
          nnn=1
          iadr=nil
4         continue
          if(pt.ne.nil)then
            if(nnn.eq.nupred)then
              iadr=pt
              goto 5
            endif
            nnn=nnn+1
            pt=cdr(pt)
            goto 4
          endif
5         continue
          ss(0)=segmen
          ss(1)=xgen(nproch)
          ss(2)=ygen(nproch)
          ss(3)=xgen(nproch+1)
          ss(4)=ygen(nproch+1)
c         teste si le point d'intersection est sur le segment
          if(.not.testpx(pp,ss))then
            cc(0)=vide
            return
          endif
c         on cree le point d'intersection
          libre=  alloc()
          if(libre.eq.nul)then
            cc(0)=vide
            return
          endif
          bd(0,libre)=point
          bd(1,libre)=pp(1)
          bd(2,libre)=pp(2)
          nuref(gauche,libre)=nuref(gauche,ad)
          nuref(droit,libre)=nuref(droit,ad)
c         deuxieme morceau de la spline
          cc(0)=spline
          cc(2)=cons(libre,cdr(iadr))
c         modif du premier morceau de la spline
          cdr(iadr)=cons(libre,nil)
          cc(1)   =length(int(cc(2)))
          bd(1,ad)=length(int(bd(2,ad)))
          if(deno.eq.0.)then
            deno=1.
          endif
          rap=long/deno
        else
          cc(0)=vide
          rap=1.
        endif
      endif
9876  continue
      rais=raison(ad)
      nurf(gauche)=nuref(gauche,ad)
      nurf1(gauche)=nuref(gauche,ad)
      nurf2(gauche)=nuref2(gauche,ad)
      nuref2(gauche,ad)=nuref(gauche,ad)
      nurf(droit)=nurf(gauche)
      nurf1(droit)=nurf1(gauche)
      nurf2(droit)=nurf2(gauche)
      nuref2(droit,ad)=nuref2(gauche,ad)
      if(abs(rap).le.epsilo)rap=1.
      nbnd      =max(int(nbnode(ad)/(1.+1./rap)),2)
      nbnode(ad)=max(int(nbnode(ad)/(1.+   rap)),2)
      return
      end
