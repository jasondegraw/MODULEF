      subroutine emshsu(cr,nbs,nsea,reft,apavue,areadj,nbt,tete
     +                 ,lsttri,ntri,s,iop,err)
c-----------------------------------------------------------------------
c     but supprimer le sommet s de la triangulation
c-----------------------------------------------------------------------
c-----------------------------------------------------------------------
      integer nbs,nbt,ntri,nsea(6,nbt),reft(nbt),apavue(nbt),areadj(2,*)
     +       ,tete,lsttri(ntri),s,err,iop
      real cr(2,nbs)
      integer p3(3),i,j,k,ie,sa,ap,as,iaa,iea,a1,a2
      real d,dsj,det
      data p3 /2,3,1/

      err = 1
      d = 1.e+36
      sa = 0
      do 20 i=1,ntri
       ie=lsttri(i)
       do 10 j=1,3
        if(nsea(j,ie).eq.s) then
          k = nsea(p3(j),ie)
          dsj = (cr(1,k)-cr(1,s))**2+ (cr(2,k)-cr(2,s))**2
          if(d.gt.dsj) then
             d = dsj
             sa = k
             goto 20
          endif
        endif
10     continue
20    continue
      if(sa.eq.0) return
      do 40 i=1,ntri
       ie=lsttri(i)
       do 30 j=1,3
        if(nsea(j,ie).eq.s) then
           nsea(j,ie) = sa
        elseif(nsea(j,ie).eq.sa) then
           lsttri(i)=-ie
           nsea(1,ie) = 0
c          print *,' on eliminer le triangle ',ie
        else
           k = j
        endif
30     continue
       if(lsttri(i).le.0) then
         as = k   + 3
         ap = p3(p3(k)) + 3
         if(nsea(as,ie).gt.0) then
           iea = nsea(as,ie)/8
           iaa = nsea(as,ie) - 8*iea
           nsea(iaa,iea) = nsea(ap,ie)
         elseif(nsea(as,ie).lt.0) then
           if(areadj(1,-nsea(as,ie))/8.eq.ie) then
             areadj(1,-nsea(as,ie)) =  nsea(ap,ie)
           else
             areadj(2,-nsea(as,ie)) =  nsea(ap,ie)
           endif
         endif
         if(nsea(ap,ie).gt.0) then
           iea = nsea(ap,ie)/8
           iaa = nsea(ap,ie) - 8*iea
           nsea(iaa,iea) = nsea(as,ie)
         elseif(nsea(ap,ie).lt.0) then
           if(areadj(1,-nsea(ap,ie))/8.eq.ie) then
            areadj(1,-nsea(ap,ie)) =  nsea(as,ie)
           else
            areadj(2,-nsea(ap,ie)) =  nsea(as,ie)
           endif
         endif
       endif
40    continue
      do 80 i=1,ntri
       ie = lsttri(i)
       if(ie.gt.0) then
c         print *,' ie =',ie
c         print *,nsea(1,ie),nsea(2,ie),nsea(3,ie)
         det = (cr(1,nsea(2,ie))-cr(1,nsea(1,ie)))
     +        *(cr(2,nsea(3,ie))-cr(2,nsea(1,ie)))
     +      -  (cr(2,nsea(2,ie))-cr(2,nsea(1,ie)))
     +        *(cr(1,nsea(3,ie))-cr(1,nsea(1,ie)))
         if( det .le.0 ) then
c           triangle de aire negative on doit le retourner
            do 70 j=1,3
             if(nsea(j,ie).eq.sa) then
              a1 = j + 3
              a2 = p3(p3(j))+3
c              t1 = nsea(a1,ie)
c              t2 = nsea(a2,ie)
c              print *,' avant retournement :',ie,t1,t2,' arete =',a1,a2
c     &               ,' 2*aire=',det
c              print *,' ie =',ie,(nsea(k,ie),k=1,6)
c              if(t1.gt.0) then
c                t1 = t1/8
c                print *,' t1 =',t1,(nsea(k,t1),k=1,6)
c              endif
c              if(t2.gt.0) then
c                 t2 = t2/8
c                 print *,' t2 =',t2,(nsea(k,t2),k=1,6)
c              endif
              call emshrt(cr,nsea,apavue,areadj,ie,a1,nbs,0,err)
              if(err.ne.0) then
c                print *, ' 2 ieme retournement'
                call emshrt(cr,nsea,apavue,areadj,ie,a2,nbs,0,err)
              endif
c              print *,' on retourne :',ie,t1,t2,' arete =',a1,a2
c     &               ,' 2*aire=',det
c              print *,' ie =',ie,(nsea(k,ie),k=1,6)
c              if(t1.gt.0) then
c                t1 = t1/8
c                print *,' t1 =',t1,(nsea(k,t1),k=1,6)
c              endif
c              if(t2.gt.0) then
c                 t2 = t2/8
c                 print *,' t2 =',t2,(nsea(k,t2),k=1,6)
c              endif
             endif
70          continue
         endif
       endif
80    continue
      err =0
      if(iop.ge.50) then
        do 100 i=1,ntri
          ie = lsttri(i)
          if(ie.gt.0) then
c          print *,' on optimise ',ie
           call emshdw (cr,nsea,apavue,6,ie,iop)
           call emshot (cr,nsea,apavue,areadj,ie,4,nbs,iop,err)
           call emshot (cr,nsea,apavue,areadj,ie,5,nbs,iop,err)
           call emshot (cr,nsea,apavue,areadj,ie,6,nbs,iop,err)
          endif
100      continue
      endif
c      print *,' on sort de emshsu ',ntri
      ntri = 0
      end
