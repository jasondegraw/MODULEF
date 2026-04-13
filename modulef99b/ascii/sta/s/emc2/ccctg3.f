      subroutine ccctg3 (c1,c2,c3,p,c,ptg,type,nb)
      real c(0:5,8),ptg(0:5,3,8)
      integer type(8),nb
      real c1(0:3),c2(0:3),c3(0:3)
      double precision p(0:3)
      double precision dccc,rccc,ccc(0:3,3),r(2,3),epsr
      real ptg1(0:3),ptg2(0:3),ptg3(0:3),ctg(0:3),det,eps2
      integer cas(2,3)
c      integer plus,moins,extern,intern,sens(2,3),inclu(2,3),ni,ns
c      parameter (plus=0,moins=1,intern=0,extern=1)
      integer i,j,k,n,ii
      logical droit
      include 'emc2_cr8.ins'
      eps2 = eps**2
      if(p(0).eq.vide) return
      do 10 i=0,3
        ccc(i,1)=c1(i)
        ccc(i,2)=c2(i)
        ccc(i,3)=c3(i)
10    continue
      epsr = 0
      do 20 i=1,3
        if(ccc(0,i).eq.droite) then
          droit = .true.
          rccc=0.
          dccc=-(ccc(1,i)*p(1)+ccc(2,i)*p(2)+ccc(3,i))
        else
          droit = .false.
          rccc=ccc(0,i)
          dccc=sqrt((ccc(1,i)-p(1))**2+(ccc(2,i)-p(2))**2)
        endif
        if(dccc.gt.rccc) then
          r(1,i) = dccc-rccc
          r(2,i) = dccc+rccc
          cas(1,i) =0
          cas(2,i) =1
c          sens(1,i)=moins
c          sens(2,i)=plus
c          inclu(1,i)=extern
c          inclu(2,i)=extern
        else
          r(1,i) = rccc-dccc
          r(2,i) = dccc+rccc
          cas(1,i) =2
          cas(2,i) =1
c          sens(1,i)=plus
c          sens(2,i)=plus
c          inclu(1,i)=intern
c          inclu(2,i)=extern
        endif
        if(droit) then
          r(2,i)= -1.
        endif
        epsr=max(r(1,i),r(2,i),epsr)
20    continue
      epsr=min(.01d0,eps*epsr)
c      print '(1x,a4,1pd10.3,1x,a3,6(1x,1pd15.8))'
c     &      ,'eps',epsr,' r = ',r
      do 50 i=1,2
       if(r(i,1).ge.0) then
       do 40 j=1,2
         if(r(j,2).ge.0..and.abs(r(i,1)-r(j,2)).le.epsr) then
          do 30 k=1,2
            if(r(k,3).ge.0..and.abs(r(i,1)-r(k,3)).le.epsr) then
c             ni = inclu(i,1)*4 + inclu(j,2)*2 + inclu(k,3)
c              ns = sens(i,1)*4 + sens(j,2)*2 + sens(k,3)
              n  = cas(i,1)*9 + cas(j,2)*3 + cas(k,3)
c             calcule de points de tangence
              ctg(0)=r(i,1)
              ctg(1)=p(1)
              ctg(2)=p(2)
              do 25 ii=1,nb
               if(     abs(ctg(0)-c(0,ii)).le.max(eps2,eps*ctg(0))
     +            .and.abs(ctg(1)-c(1,ii)).le.max(eps2,eps*ctg(1))
     +            .and.abs(ctg(2)-c(2,ii)).le.max(eps2,eps*ctg(2))) then
                 return
               endif
25            continue
              nb = nb + 1
              if(nb.gt.8) then
                  print *,' ccctgc:c''est ETRANGE on a plus '
     +                   ,'de 8 solutions (GRAVE ERREUR)!'
                  print *,' cercle rater = ',ctg
                  return
              endif
              call ptgcc (ptg1,ctg,c1,0.)
              call ptgcc (ptg2,ctg,c2,0.)
              call ptgcc (ptg3,ctg,c3,0.)
              det = (ptg2(1)-ptg1(1))*(ptg3(2)-ptg1(2))
     +            - (ptg2(2)-ptg1(2))*(ptg3(1)-ptg1(1))
              if(det.gt.0) then
                n = n + 0
c               print *,' i,j,k +',i,j,k
c     & ,'inclu',ni,inclu(i,1),inclu(j,2),inclu(k,3)
c     & ,' sens ',ns,sens(i,1),sens(j,2),sens(k,3),' n = ',ni+1,9+ns
c     & ,' cas ',n,cas(i,1),cas(j,2),cas(k,3),
              else
                n = n + 27
c                print *,' i,j,k -',i,j,k
c     &   ,'inclu',ni,inclu(i,1),inclu(j,2),inclu(k,3)
c     &   ,' sens ',ns,sens(i,1),sens(j,2),sens(k,3),' n = ',ni+1,15-ns
c     &   ,' cas ',n,cas(i,1),cas(j,2),cas(k,3)
              endif
              c(0,nb) = ctg(0)
              c(1,nb) = ctg(1)
              c(2,nb) = ctg(2)
              ptg(0,1,nb) = ptg1(0)
              ptg(1,1,nb) = ptg1(1)
              ptg(2,1,nb) = ptg1(2)
              ptg(0,2,nb) = ptg2(0)
              ptg(1,2,nb) = ptg2(1)
              ptg(2,2,nb) = ptg2(2)
              ptg(0,3,nb) = ptg3(0)
              ptg(1,3,nb) = ptg3(1)
              ptg(2,3,nb) = ptg3(2)
              type(nb) = n
            endif
30        continue
        endif
40     continue
       endif
50    continue
      end
