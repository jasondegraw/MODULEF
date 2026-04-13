      subroutine mshfrt (c,nu,nbs,arete,nba,sd,nbsd,reft,w,iop,err)
      integer nbs,c(2,nbs),nu(6,nbs+nbs-2),reft(2*(nbs-1))
      integer nba,nbsd,arete(2,nba),sd(2,nbsd),err,w(*),iop
      integer i,j,nbt,is,ie,nbac,nbacpp,err1,itera
      integer ss1,s1,s2,t,ta,is1,s2t,s3t,det2,det3,a,ap,isd,jsd
      integer p3(1:3),impre
      integer vvide
      parameter (vvide=-2**30)
      include 'emc2_cr8.ins'
      data p3/2,3,1/
 
      impre=mod(iop,10)
      if(nba.eq.0) return
      nbt = nbs+nbs-2
      if(iop.ge.70) then
         pause
         call clnfnt
         call ligh3 (-1,-1,verts)
      endif
      do 10 i=1,nbs
       reft(i)=0
10    continue
      do 20 i=1,nba
       reft(arete(1,i))=vvide
       reft(arete(2,i))=vvide
20    continue
      nbac = 0
      do 30 a=1,nba
       s1=min(arete(1,a),arete(2,a))
       s2=max(arete(1,a),arete(2,a))
       if(s1.eq.s2) then
         print *,' WARNING :mshfrt l''arete ',i,' de sommets :',s1,s2
     +         ,' est degeneree'
         nbac = nbac + 1
       else
         w(a)=reft(s1)
         reft(s1)=a
         if(iop.ge.50) then
           call mov2to(float(c(1,s1)),float(c(2,s1)))
           call lin2to(float(c(1,s2)),float(c(2,s2)))
         endif
       endif
30    continue
      nbacpp = 1
      itera = 0
      err1 = 0
50    continue
      itera = itera + 1
      if(err1.ne.0) then
        err=err1
        return
      endif
      if(nbac.lt.nba) then
        if(nbacpp.eq.0) then
          print *,' fatal ERROR mshfrt :l''algorithme boucle :'
     +           ,nba,nbac,' iteration =',itera
          if(impre.ge.9) then
            print *,' dump '
            print *,' nbt = ',nbt,' nbs =',nbs
            print *,' tetes de listes ='
            print '(6(i5,i9,'';''))',(i,reft(i),i=1,nbs)
            print *,' chainage  = '
            print '(4(i5,i6,i6,'';''))',(i,w(i),i=1,nba)
            print *,' arete = '
            print '(4(i5,i6,i6,'';''))'
     +                       ,(i,arete(1,i),arete(2,i),i=1,nba)
            print *,' i , nu(1:6,i) = '
            print '(10(i5,6(i12)/))',(i,(nu(j,i),j=1,6),i=1,nbt)
          endif
          do 70 i=1,nbs
            a = reft(i)
60          continue
            if(a.gt.0) then
              s1 = arete(1,i)
              s2 = arete(2,i)
              print *,' arete ',a,'  s1 = ',s1,' s2 = ',s2
              if(iop.ge.10) then
                call txt2d('O',1,float(c(1,s1)),float(c(2,s1)))
                call txt2d('X',1,float(c(1,s2)),float(c(2,s2)))
              endif
              a=w(a)
              goto 60
            endif
70        continue
          if(iop.ge.10) pause
          err = 7
          return
        endif
c---------------------------------------------------------------------
c     on s'occupe des aretes a forcer
c---------------------------------------------------------------------
        if(impre.ge.9) print *,'   on s''occupe des aretes a forcer'
        nbacpp = 0
        do 120 ie=1,nbt
         if(nu(5,ie).ne.0) then
           do 110 is=1,3
            s1  =nu(    is ,ie)
            s2t =nu( p3(is),ie)
            ss1 = min(s1,s2t)
            ap = 0
            a = reft(ss1)
80          continue
            if(a.gt.0) then
              s2 = max(arete(1,a),arete(2,a))
cx              t    = ie
cx              ta   = 0
              if(s2.eq.max(s1,s2t)) then
                if(iop.ge.70) call mshdrw(c,nu,6,ie,iop)
                if(nu(is+3,ie).gt.0) then
                  ta = nu(is+3,ie) /(2**3)
                  i  = nu(is+3,ie)-(2**3) * ta
                  nu(i,ta)=vvide
                endif
                nu(is+3,ie)=vvide
                goto 100
              endif
              ap = a
              a  = w(a)
              goto 80
            endif
            if(itera.eq.1) goto 110
            ss1 = s1
            ap = 0
            a = reft(ss1)
90          continue
            if(a.gt.0) then
              s2 = max(arete(1,a),arete(2,a))
              t    = ie
              ta   = 0
c             recherche si l' element coupe l''arete a
              is1  = is
              s3t  = nu(p3(p3(is)),t)
              det2 =  (c(1,s2t)-c(1,s1))*(c(2,s2)-c(2,s1))
     +              - (c(2,s2t)-c(2,s1))*(c(1,s2)-c(1,s1))
              det3 =  (c(1,s3t)-c(1,s1))*(c(2,s2)-c(2,s1))
     +              - (c(2,s3t)-c(2,s1))*(c(1,s2)-c(1,s1))
              if(impre.ge.9) then
                print *,'t,is,det2,det3,s1,s2,s2t,s3t = '
     +                 , t,is,det2,det3,s1,s2,s2t,s3t
              endif
              if(det2.gt.0.and.det3.lt.0) then
                call mshfr1 (c,nu,nbs,t,ta,is1,s2,iop,err)
                if(err.ne.0) return
                goto 100
              elseif(det2.eq.0.and.reft(s2t).eq.0) then
                print *,' fatal ERROR mshfrt: le point ',s2t
     +                 ,' qui ne doit pas etre frontiere , l''est'
                err1 = 10
              elseif(det3.eq.0.and.reft(s3t).eq.0) then
                print *,' fatal ERROR mshfrt: le point ',s3t
     +                 ,' qui ne doit pas etre frontiere , l''est'
                err1 = 10
              endif
              ap = a
              a  = w(a)
              goto 90
            endif
            goto 110
100         continue
            nbacpp = nbacpp + 1
            if(ap.eq.0) then
              reft(ss1)=w(a)
            else
              w(ap)=w(a)
            endif
            if(nbac+nbacpp.eq.nba) goto 130
110         continue
         endif
120      continue
        nbac = nbac + nbacpp
        goto 50
      endif
130   continue
c-----------------------------------------------------------------------
c     prise en compte des sous domaines
c-----------------------------------------------------------------------
      do 140 i=1,nbs+nbsd+nbsd
       w(i)=0
140   continue
      do 150 i=1,nbsd
       a = abs(sd(1,i))
       s1=min(arete(1,a),arete(2,a))
       w(i+i)=w(s1+nbsd+nbsd)
       w(s1+nbsd+nbsd)=i
150   continue
      do 180 t=1,nbt
       reft(t)=vvide
       if(nu(6,t).ne.0) then
         do 170 i=1,3
           ss1=min(nu(i,t),nu(p3(i),t))
           jsd = nbsd+nbsd+ss1
160        continue
           isd=w(jsd)
           if(isd.gt.0) then
             a=sd(1,isd)
             if(a.gt.0) then
               if(nu(i,t).eq.arete(1,a).and.nu(p3(i),t).eq.arete(2,a))
     +                                                 then
                 reft(t)=sd(2,isd)
                 w(isd+isd-1) = t
                 w(jsd)=w(isd+isd)
                 goto 170
               endif
             elseif(a.lt.0) then
               if(nu(i,t).eq.arete(2,-a).and.nu(p3(i),t).eq.arete(1,-a))
     +                                                 then
                 reft(t)=sd(2,isd)
                 w(isd+isd-1) = t
                 w(jsd)=w(isd+isd)
                 goto 170
               endif
             else
               print *,' fatale ERREUR sous domaine ',isd,' arete nulle'
               err=11
             endif
             jsd = isd+isd
             goto 160
           endif
170      continue
       endif
180   continue
      do 190 isd=1,nbsd
       if(w(isd+isd-1).eq.0 ) then
         err= 11
         print *,' fatale ERREUR mshfrt le sous domaine ',isd
     +          ,' n''est reference par aucun element '
         print *,' revoir l''orientation '
     +          ,' ou la definition des sous domaines'
       else
         w(isd+isd)=3
       endif
190   continue
      if(err.ne.0) then
        print *,'fatal ERROR mshfrt :les sous domaines sont mal definit'
        print *,' l''arete ',a,' est reference plus d''une fois '
        print *,' nombre de sous domaine ',nbsd
        print '(a,/,10(/,i4,a,i10,a,i10))','sous domaine '
     +        ,(i,' arete= ',sd(1,i),' ref= ',sd(2,i),i=1,nbsd)
        return
      endif
 
      if(iop.ge.80) call clnfnt
      i=nbsd+nbsd
200   continue
      if(i.gt.0) then
        w(i)=w(i)+1
        if(w(i).le.6) then
          ta=nu(w(i),w(i-1))
          if(ta.gt.0) then
            ta = ta / (2**3)
            if(nu(1,ta).gt.0) then
              if(iop.ge.80) call mshdrw(c,nu,6,ta,iop)
              nu(1,ta)=-nu(1,ta)
              if(reft(ta).ne.reft(w(i-1))) then
                if(reft(ta).ne.vvide) then
                  print *,' mshfrt :ERROR sous domaine element ',ta
     +               ,' ref old = ',reft(ta),' ref new = ',reft(w(i-1))
                else
                  reft(ta)=reft(w(i-1))
                endif
                w(i+1)=ta
                w(i+2)=3
                i=i+2
              endif
            endif
          endif
        else
          i=i-2
        endif
        goto  200
      endif
      do 220 ie=1,nbt
       if(reft(ie).ne.vvide) then
         nu(1,ie)=abs(nu(1,ie))
       else
         do 210 i=1,6
          nu(i,ie)=0
210      continue
       endif
220   continue
      end
