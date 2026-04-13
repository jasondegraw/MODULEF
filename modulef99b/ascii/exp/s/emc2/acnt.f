      subroutine acnt(ar,cc)
      real ar(0:5),cc(0:5)
c
c      on sait que l'arc ar est tangent a l'objet cc
c     pour faire un bel arrondi, elle modifie cc
c        ceci ne peut se faire que si cc a pour type arc ou segment
c
      include 'emc2_commons.ins'
c
      external dtp1xx,atang2
      real dtp1xx,atang2
 
      real p1(0:3),p2(0:3),pp(0:3),dist1,dist2,tg1(2),tg2(2),tg(2)
     +    ,a1,a0,pvct,dx,dy
 
c     premier point de l'arc
      p1(0)=0.
      p1(1)=ar(3)
      p1(2)=ar(4)
c     deuxieme point de l'arc
      dx=ar(3)-ar(1)
      dy=ar(4)-ar(2)
      p2(0)=0.
      p2(1)=ar(1) + dx*cos(ar(5)) - dy*sin(ar(5))
      p2(2)=ar(2) + dx*sin(ar(5)) + dy*cos(ar(5))
c     distances de p1 et p2 a cc
      dist1=dtp1xx(p1,cc)
      dist2=dtp1xx(p2,cc)
c     tangentes aux extremitees de l'arc ar (orientees vers son exterieu
      tg1(1)=  p1(2)-ar(2)
      tg1(2)=-(p1(1)-ar(1))
      tg2(1)=-(p2(2)-ar(2))
      tg2(2)=  p2(1)-ar(1)
      if(ar(5).lt.0.)then
         tg1(1)=-tg1(1)
         tg1(2)=-tg1(2)
         tg2(1)=-tg2(1)
         tg2(2)=-tg2(2)
      endif
c     pp,tg point et la tangente en ce point qui est le plus proche de c
      pp(0)=0.
      if(dist1.lt.dist2)then
        pp(1)=p1(1)
        pp(2)=p1(2)
        tg(1)=tg1(1)
        tg(2)=tg1(2)
      else
        pp(1)=p2(1)
        pp(2)=p2(2)
        tg(1)=tg2(1)
        tg(2)=tg2(2)
      endif
 
      if(cc(0).eq.segmen)then
c        print*,'cc est un segment',cc(1),cc(2),cc(3),cc(4)
        call ligh3(-1,-1,fond)
        call draw(cc)
        if((cc(1)-pp(1))*tg(1)+(cc(2)-pp(2))*tg(2).gt.0.)then
          cc(3)=pp(1)
          cc(4)=pp(2)
        else
          cc(1)=pp(1)
          cc(2)=pp(2)
        endif
        call ligh3(-1,-1,colove)
        call draw(cc)
      elseif(cc(0).eq.arc)then
c        print*,'cc est un arc',cc(1),cc(2),cc(3),cc(4),cc(5)
        call ligh3(-1,-1,fond)
        call draw(cc)
        a0=atang2(pp(2)-cc(2),pp(1)-cc(1))
        a1=atang2(cc(4)-cc(2),cc(3)-cc(1))
c       on rend a0 et a1 de meme signe ( >0)
        if(a0.lt.0.)then
          a0=a0+2.*pi
        endif
        if(a1.lt.0.)then
          a1=a1+2.*pi
        endif
        pvct=(pp(1)-cc(1))*tg(2)-(pp(2)-cc(2))*tg(1)
        print*,'acnt:a0=',a0,' a1=',a1,' pvct=',pvct,' cc(5)=',cc(5)
        if(pvct.gt.0.)then
          if(cc(5).gt.0.)then
c           on bouge le point p1 de cc
            cc(3)=pp(1)
            cc(4)=pp(2)
            cc(5)=mod(abs(cc(5)+a1-a0),2.*pi)
          else
c           on bouge le point p2 de cc (c'est a dire rien que l'angle)
            if(a1-a0.lt.0.)then
              cc(5)=-(a1-a0+2.*pi)
            else
              cc(5)=-mod(a1-a0,2.*pi)
            endif
          endif
        else
          if(cc(5).gt.0.)then
c           on bouge le point p2 de cc (c'est a dire rien que l'angle)
            if(a0-a1.lt.0.)then
               cc(5)=a0-a1+2.*pi
             else
               cc(5)=mod(a0-a1,2.*pi)
             endif
          else
c           on bouge le point p1 de cc
            cc(3)=pp(1)
            cc(4)=pp(2)
            cc(5)=-mod(abs(cc(5)-a0+a1),2.*pi)
          endif
        endif
        call ligh3(-1,-1,colove)
        call draw(cc)
      endif
      return
      end
