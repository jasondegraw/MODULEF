      subroutine mshrgl (cc,nrfs,nsb,nnu,w1,w,ntb,omega,itermx,eeps,iop)
c
c
c regularisation par moyenne barycentrique
c-----------------------------------------
      integer itermx
      integer nsb,ntb,nrfs(nsb),nnu(3*ntb),w1(0:nsb),w(3*ntb),iop
      real bx,by,err,omega,depx,depy,eeps,dx,xmin,xmax,ymin,ymax
      integer iter,i1,i2,i,j,is,impre,k,ic
      real cc(2,nsb)

      impre = mod(iop,10)
      xmin=cc(1,1)
      ymin=cc(2,1)
      xmax=cc(1,1)
      ymax=cc(2,1)
      do 10 ic=1,nsb
       xmin=min(cc(1,ic),xmin)
       ymin=min(cc(2,ic),ymin)
       xmax=max(cc(1,ic),xmax)
       ymax=max(cc(2,ic),ymax)
10    continue
      dx = max(xmax-xmin,ymax-ymin)
c-------graphique-------------
      if(iop.ge.10) then
        call masqu2 ( xmin - dx*.01  ,xmin + dx * 1.01
     +              , ymin - dx*.01  ,ymin + dx * 1.01 )
      endif
c-----------------------------
      do 50 iter=1,itermx
       err = 0
       i2 = w1(0)
c------------graphique------trace a la fin de chaque iteration---
       if(iop.ge.30.and.(iop.ge.40.and.iter.eq.1)) then
          call clnfnt
          do 15 j=1,ntb
           call mshdr1(cc,nnu,3,j,iop)
15        continue
       end if
c--------------------------------
       do 40 is=1,nsb
        i1 = i2 + 1
        i2 = w1(is)
        if(i2.ge.i1.and.nrfs(is).eq.0) then
          bx = 0
          by = 0
          do 20 i=i1,i2
           if(mod(w(i),3).eq.0) then
            k = w(i) - 2
           else
            k = w(i) + 1
           endif
           bx = bx + cc(1,nnu(k))
           by = by + cc(2,nnu(k))
20        continue
          bx = bx / (i2-i1+1)
          by = by / (i2-i1+1)
          depx=omega*(cc(1,is)-bx)
          depy=omega*(cc(2,is)-by)
          cc(1,is)=cc(1,is)-depx
          cc(2,is)=cc(2,is)-depy
          err = max(err,abs(depx),abs(depy))
c-----------graphique-------trace au fur et a mesure----
          if(iop.ge.40) then
            do 30 i=i1,i2
             call mshdr1(cc,nnu,3,(w(i)+2)/3,iop)
30          continue
          endif
c-------------------------------
        endif
40     continue
       if(impre.ge.3) print *,' iteration ',iter
     +                       ,' deplacement maximal : ',err,err/dx
       if(err.le.eeps*dx) then
c------------graphique------trace a la fin de la regularisation---
          if(iop.ge.20.and.iop.lt.40) then
              call clnfnt
              do 46 j=1,ntb
              call mshdr1(cc,nnu,3,j,iop)
46            continue
          end if
c--------------------------------
          return
        end if
50    continue
      print *,' WARNING mshrlg : on a pas converge en ',itermx
     +       ,' iterations'
      end
