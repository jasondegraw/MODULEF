      subroutine image(xmin,xmax,ymin,ymax,trace)
      real xmin,xmax,ymin,ymax !renvoie l'encombrement de la courbe
      integer trace            ! 0= on trace, sinon on ne trace pas
       include 'td2d.ins'
c===============================================================
        integer i,imax,j
        parameter(imax=1000)
        real t,tmin,tmax,s,x(imax),y(imax)

        tmin=0.001
        tmax=18.
        s=0.02
        i=0
        if(trace.ne.0)then
          xmin=infini
          xmax=-infini
          ymin=infini
          ymax=-infini
        endif
        
        do 1 t=tmin,tmax,s
          i=i+1
          if(i.gt.imax)goto 2
          x(i)=cos(5.*t)+sin(3.*t)
          y(i)=1.+sin(t/2.)
          if(trace.ne.0)then
            xmin=min(xmin,x(i))
            xmax=max(xmax,x(i))
            ymin=min(ymin,y(i))
            ymax=max(ymax,y(i))
          endif
1       continue          
2       continue
        if(trace.eq.0)then
          call mov2to(x(1),y(1))
          do 7 j=2,i
            call lin2to(x(j),y(j))
7         continue
        endif
      end
