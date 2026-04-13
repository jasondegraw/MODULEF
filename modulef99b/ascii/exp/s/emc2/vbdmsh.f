      subroutine vbdmsh
      include 'emc2_commons.ins'
      integer i,j,k,a8,k8,mod3(1:7)
      data mod3/2,3,1, 2,3,1, 2/
      print *,' verif bd mesh '
cw
cw      do 1 i=1,max(ptbd,finbd,finbd3)
cw        if(bd(0,i).eq.arc.or.bd(0,i).eq.segmen.or.bd(0,i).eq.spline)
cw     +  then
cwc         suppression des points extremite
cw          if(nuref1(gauche,i).le.0.or.nuref1(gauche,i).gt.finbd3) then
cw            print *,'probleme dans la bd ext1 en:',i,nuref1(gauche,i)
cw     +             ,finbd3
cw            finbd3 = finbd3 + 1
cw            nuref1(gauche,i)=finbd3
cw            nuref1(droit,i)=finbd3
cw            nuref(gauche,finbd3) = 0
cw            nuref(droit,finbd3) = 0
cw            bd(0,finbd3) = point
cw            bd(1,finbd3) = 0
cw            bd(2,finbd3) = 0
cw          endif
cw          if(nuref2(gauche,i).le.0.or.nuref2(gauche,i).gt.finbd3) then
cw            print *,'probleme dans la bd ext2 en:',i,nuref2(gauche,i)
cw     +             ,finbd3
cw            finbd3 = finbd3 + 1
cw            nuref2(gauche,i)=finbd3
cw            nuref2(droit,i)=finbd3
cw            nuref(gauche,finbd3) = 0
cw            nuref(droit,finbd3) = 0
cw            bd(0,finbd3) = point
cw            bd(1,finbd3) = 0
cw            bd(2,finbd3) = 0
cw          endif
cw        endif
cw1     continue
      do 100 i=1,nbt
       if(nsea(1,i).gt.0) then
        do 80 j=4,6
          k=nsea(j,i)
          if(k.gt.0) then
           k8 = k/8
           a8 = k-8*k8
           if(k8.le.0.or.k8.gt.nbt) then
              print *,'ERREUR t a =',i,j,' TA AA =',k8,a8
           elseif(a8.lt.4.or.a8.gt.6) then
              print *,'ERREUR t a =',i,j,' TA AA =',k8,a8
           elseif(nsea(a8,k8).ne.j+i*8) then
            print *,' ERREUR adjtri t  ',i,' s=',(nsea(k,i),k=1,6)
            print *,'               ta ',k8,' s=',(nsea(k,k8),k=1,6)
           else
            if(nsea(a8-3,k8).ne.nsea(mod3(j),i)) then
              print *,' ERREUR somme1 t  ',i,' s=',(nsea(k,i),k=1,6)
              print *,'               ta ',k8,' s=',(nsea(k,k8),k=1,6)
            elseif(nsea(mod3(a8),k8).ne.nsea(j-3,i)) then
              print *,' ERREUR somme2 t  ',i,' s=',(nsea(k,i),k=1,6)
              print *,'               ta ',k8,' s=',(nsea(k,k8),k=1,6)
            endif
           endif
          elseif(k.lt.0) then
          else
          print *,'BIZARRE il y a des triangles frontiere sans ref ',i,j
          endif
80      continue        
       endif
100   continue
      end
