      subroutine mshfsm (isom,iare,lst,llst)
      include 'emc2_commons.ins'
      integer isom,iare,jsom,jare
      integer p3(1:3),nexta(4:6,1:2),i,i1,i2,j,j1,k,t,t1,sens,somm,aa
     +       ,ptrot,told,abd,sbd1,sbd2,ibd
      integer llst,lst(3,*),lfrt,iter,nbfiss,un,mxfiss,nbs1
      parameter (mxfiss=64)
      integer sfiss(0:mxfiss)
      real xx(3),yy(3)
      data nexta/  6,4,5,  5,6,4 /
      data p3 /2,3,1/
c----------------------------------------------------------------------
c     def lst
c      on tourne autour du sommet dans le sens direct
c      -----------------------------------------------
c      i) si lst(1,i) >0 alors c'est un numero de triangle
c                               et lst(2,i) = numero un sommet
c                               dans le traingle
c      ii) si lst(1,i) <0 alors c'est - un numero arete
c                               et lst(2,i) donne: extremite
c                                 et le sens du support
c                                1 extremite
c                                2 extremite
c      iii)si lst(1,i) = 0 =>  on rancontre la frontiere
c----------------------------------------------------------------------
      nbs1 = nbs
      jsom = abs(isom)
      jare = iare
      sens = 1
      ptrot = jsom
      somm = aretbd(ptrot,jare)
c      print *,('+',i=1,79)
c      print *,' mshfsm : on tourne autour de ',somm,' en partant de '
c     +       ,jsom,jare
      t = areadj(jsom,jare)
      llst = 1
      lst(1,llst) = -jare
      lst(2,llst) = jsom
      iter = 0
10    continue
      iter = iter + 1
      if(iter.gt.1000) then
        print *,' mshfsm ca boucle autour du sommet ',somm,
     +          ' pb maillage : on saute ce sommet '
        return
      endif
      if(t.gt.0) then
c       t est un triangle
c----------------------------------
        aa = t
        t = aa/2**3
        aa = aa - t*2**3
        if(sens.eq.1) then
          i = aa - 3
        else
          i = p3(aa - 3)
        endif
        llst = llst + 1
        lst(1,llst) = t
        lst(2,llst) = i
        told = t
        t = nsea( nexta( aa ,sens),t)
        goto 10
      elseif(t.lt.0) then
c       t est une arete
c----------------------------------
        t = -t
c------
c        print *,'on butte sur une arete ',t,' frontiere de sous domaine
c     +         ,' les triangles adjacents :',areadj(1,t)/8,areadj(2,t)/
        if(t.ne.jare) then
          llst = llst + 1
          lst(1,llst) =  -t
          if(areadj(1,t)/2**3.eq.told) then
            t1 = areadj(2,t)
          else
            t1 = areadj(1,t)
          endif
          if(aretbd(1,t).eq.somm) then
            lst(2,llst) = 1
          else
            lst(2,llst) = 2
          endif
          t = t1
          goto 10
        else
c          print *,' on a retrouver l''arete de depart',t
        endif
      else
c        print *,'on butte sur la frontiere'
c----------------------------------
        if(sens.eq.1) then
c          print *,'on repart dans l''autre sens'
          llst = llst + 1
          lst(1,llst) = 0
          lst(2,llst) = 0
          lfrt = llst
          sens = 2
          ptrot = 3 - jsom
          t = areadj(ptrot,jare)
          goto 10
        endif
      endif
      if(sens.eq.2) then
c       on retourne la partie apres la frontiere
        i=lfrt+1
        j=llst
20      continue
        if(i.lt.j) then
          k        = lst(1,i)
          lst(1,i) = lst(1,j)
          lst(1,j) = k
          k        = lst(2,i)
          lst(2,i) = lst(2,j)
          lst(2,j) = k
          i = i + 1
          j = j - 1
          goto 20
        endif
      endif
      llst = llst + 1
      lst(1,llst) = lst(1,1)
      lst(2,llst) = lst(2,1)
c     construction des sommets de la fissure
      nbfiss = 0
      un = 0
      sfiss(nbfiss) = 0
      do 30 i=1,llst
       if(lst(1,i).gt.0) then
         if(nbfiss.le.mxfiss)  sfiss(nbfiss) = nsea(lst(2,i),lst(1,i))
         un = 1
       elseif(lst(1,i).lt.0) then
         if(fissur(abs(refa(-lst(1,i))))) then
           nbfiss = nbfiss + un
           if(nbfiss.le.mxfiss) sfiss(nbfiss) = 0
           un = 0
         else
           un = 1
         endif
       else
         nbfiss = nbfiss + un
         if(nbfiss.le.mxfiss) sfiss(nbfiss) = 0
         un = 0
       endif
       lst(3,i) = nbfiss
30    continue
      if(sfiss(0).eq.0) then
        if(sfiss(nbfiss).ne.0) then
          sfiss(0) = sfiss(nbfiss)
        else
           print *,'mshfsm: le nombre de fissure du sommet '
     +       ,somm,nsorig(somm) ,' = ',nbfiss,' sommet ='
     +       , (sfiss(i),i=0,nbfiss)
          print *,'mshfsm: pb soft autour du sommet ',somm
     +           ,' on ne le fissure pas'
          sfiss(0) = somm
          nbfiss=0
        endif
      elseif(sfiss(nbfiss).eq.0) then
        sfiss(nbfiss) = sfiss(0)
      endif
c      if(nbfiss.gt.1.and.abs(refa(jare)).ne.abs(refs(somm)))
c     +      print *,'mshfsm: le nombre de fissure du sommet '
c     +       ,somm,nsorig(somm) ,' = ',nbfiss,' sommet ='
c     +       , (sfiss(i),i=0,nbfiss)
      if(nbfiss.gt.mxfiss) then
        call scrtch(' on ne peut pas fissurer:'//
     + ' il y a plus de 64 fissures sur un sommet')
        print *,' il y a plus de 64 fissures sur un sommet:',nbfiss
        nbfiss = 0
      endif
      if(nbfiss.gt.1) then
c      verification que tout les sommet fissures sont differents
c -------------------------------------------------------------
       do 50 i=1,nbfiss
        do 40 j=1,i
         if(        sfiss(i).eq.sfiss(j)
     +      .and.( i.ne.j.or.sfiss(i). eq .nsorig(sfiss(i)) )
     +     ) then
c         il faut cree un point
          if(nbs.lt.nbpmx.and.finbd3.lt.mxbd) then
            nbs = nbs + 1
c            print *,'mshfsm: on cree le point',nbs
            cr(1,nbs) = cr(1,somm)
            cr(2,nbs) = cr(1,somm)
            refs(nbs) = finbd3
            abcurv(nbs) = abcurv(sfiss(i))
            nsorig(nbs) = nsorig(sfiss(i))
            ibd = abs(refs(sfiss(i)))
            sfiss(i) = nbs
            if(bd(0,ibd).eq.point) then
              finbd3 = finbd3 + 1
              bd(0,finbd3) = point
              bd(1,finbd3) = cr(1,sfiss(i))
              bd(2,finbd3) = cr(2,sfiss(i))
              bd(3,finbd3) = 0
              bd(4,finbd3) = 0
              bd(5,finbd3) = 0
              nuref(gauche,finbd3) = nuref(gauche,ibd)
              nuref(droit,finbd3) =  nuref(gauche,ibd)
              refs(nbs) = finbd3
            else
              if(nbfiss.ne.2.or.abs(refa(jare)).ne.ibd) then
                print *,' mshfsm : BIZARRE pb soft ou mesh faux'
     +           ,' i=',i,',sfiss(i)=',sfiss(i),refa(jare),ibd
     +           ,',nbfiss=',nbfiss
                print *,' -------------------------------------'
                refs(sfiss(i)) = ibd
              else
c               dans ce cas il ne peut pas y avoir de frontiere
                if(jsom.eq.1) then
                  refs(abs(sfiss(2))) =  ibd
                  refs(abs(sfiss(1))) = -ibd
                else
                  refs(abs(sfiss(2))) = -ibd
                  refs(abs(sfiss(1))) =  ibd
                endif
              endif
            endif
          else
            call scrtch('trop de sommet generer on ne peut pas fissure')
          endif
         endif
40      continue
50     continue
      else
c      le sommet n'est pas fissure
c-------------------------------------
       sfiss(1)  = nsorig(somm)
       sfiss(0)  = nsorig(somm)
      endif
      sfiss(0) = sfiss(nbfiss)
c--------- ruse pour visualiser la fissure -----------------------------
c     on ne cree pas le point correct mais un point deplace
      if (nbfiss.gt.1) then
        do 52 i =1,nbfiss
         j = sfiss(i)
         fissur(abs(refs(j)))=.true.
         if(j.gt.nbs1) then
            j1 = 1
            cr(1,j) = cr(1,somm)
            cr(2,j) = cr(2,somm)
            do 35 k=1,llst-1
             if(lst(1,k).gt.0) then
               if(sfiss(lst(3,k)).eq.j) then
                 j1 = j1 + 12
                 i1 = nsea(p3(lst(2,k)),lst(1,k))
                 i2 = nsea(p3(p3(lst(2,k))),lst(1,k))
                 cr(1,j) = cr(1,j) + 10*cr(1,somm) + cr(1,i2)+cr(1,i1)
                 cr(2,j) = cr(2,j) + 10*cr(2,somm) + cr(2,i2)+cr(2,i1)
               endif
             endif
35         continue
           cr(1,j) = cr(1,j) / j1
           cr(2,j) = cr(2,j) / j1
         endif
52      continue
      else
        fissur(abs(refs(somm)))=.false.
      endif
c-----------------------------------------------------------------------
c     update de nsea des triangles
      do 60 i=1,llst
       if(lst(1,i).gt.0) then
        if(nsorig(sfiss(lst(3,i))).ne.sfiss(lst(3,i))) then
          do 55 j=1,3
           xx(j)=cr(1,nsea(j,lst(1,i)))
           yy(j)=cr(2,nsea(j,lst(1,i)))
55        continue
          call poly2f(xx,yy,3,fond,pafond,0)
          xx(lst(2,i)) = cr(1,sfiss(lst(3,i)))
          yy(lst(2,i)) = cr(2,sfiss(lst(3,i)))
          call poly2f(xx,yy,3,fond,pafond,2)
        endif
        nsea(lst(2,i),lst(1,i)) = sfiss(lst(3,i))
       endif
60    continue
c      print *,' mshfsm : sortie llst =',llst,'-------------------------
      if(isom.ge.0) return
c ----------------------------------------------------------------------
c     on fait l'init de la bd de l'appli3 nuref1 et nuref2
c     sont des pointeur sur des point de la bd si isom < 0
c-----------------------------------------------------------------------
      ibd = abs(refs(somm))
      if(bd(0,ibd).ne.point) return
      sbd1 = abs(refs(sfiss(lst(3,llst-1))))
      do 70 i=1,llst-1
       if(lst(1,i).lt.0) then
         abd  = abs(refa(-lst(1,i)))
         sbd2 = abs(refs(sfiss(lst(3,i))))
c         print *,'bd=',abd,' sommet avant =',sbd1,' sommet apres =',sbd
         if(adp1(abd).eq.ibd) then
           nuref(gauche,sbd1) = nuref1(droit ,abd)
           nuref(droit, sbd1) = nuref1(droit ,abd)
           nuref(gauche,sbd2) = nuref1(gauche,abd)
           nuref(droit, sbd2) = nuref1(gauche,abd)
           nuref1(droit ,abd) = sbd1
           nuref1(gauche,abd) = sbd2
           adp1(abd) = - adp1(abd)
         endif
         if(adp2(abd).eq.ibd) then
           nuref(gauche,sbd2) = nuref2(droit ,abd)
           nuref(droit, sbd2) = nuref2(droit ,abd)
           nuref(gauche,sbd1) = nuref2(gauche,abd)
           nuref(droit, sbd1) = nuref2(gauche,abd)
           nuref2(droit ,abd) = sbd2
           nuref2(gauche,abd) = sbd1
           adp2(abd) = - adp2(abd)
         endif
         sbd1 = sbd2
       endif
70    continue
      end
