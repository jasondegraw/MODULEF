      subroutine drwmsh (ksd,opt)
c
c     tracer d'un sous domaine ksd ou de tous si ksd = 0
c     si opt = 1 => on efface
c     si opt < 1 => on trace
c     si optdrw = 1  => on ne trace pas les ref 
c
      include 'emc2_commons.ins'
      integer i,i7,j,k,ie,iep,ie1,isd,ksd,isd1,isd2,typet,opt
      real q(3,3),det,xmin,xmax,ymin,ymax,hh,xx,yy
      logical notrf,trrft,ltrace,sdorgi
      integer at,bda,coula,couls,coulsd,cou1rf
      character*7 ch7
      external cou1rf,emshge
      logical emshge

      call commen('DEBUT DRWMSH')
      fissur(0) =.false.
      if(ksd.eq.0) then
         if(nbt.gt.0) then
           msqoto(1) = 1.e+30
           msqoto(2) =-1.e+30
           msqoto(3) = 1.e+30
           msqoto(4) =-1.e+30
         endif
         isd1=1
         isd2=nbsd
      else
         isd1=ksd
         isd2=ksd
      endif
c     dans work on va marquer les aretes et les triangles,les sommets
c        deja dessiner
      do 5 i=1,nbt+nba+finbd3
       work(i)=0
5     continue
      do 100 isd =isd1,isd2
       trrft = .false.
       if(refsd(isd).ne.videsd) then
         notrf= ptorsd(isd).eq.isd
         call thick(mince)
         coulsd = cou1rf(refsd(isd))
         sdorgi=  ptorsd(isd).eq.isd
         if(opt.eq.1) coulsd = fond
         call ligh3(-1,-1,coulsd)
         if(notrf) then
           typet=0
         else
           typet=2
         endif
         call draw3(typet)
         iep = 0
         ie = tetsd(ptorsd(isd))
10       continue
         if(ie.eq.finsd) then
            goto 100
         elseif(nsea(1,ie).le.0) then
c          suppression des element vides
           if(iep.eq.0) then
             tetsd(ptorsd(isd))=reft(ie)
           else
             reft(iep)=reft(ie)
           endif
c          chainage de elements vide
c          print *,'drwmsh: on dechaine l''element ',ie,reft(ie),finsd
           ie1 = reft(ie)
           reft(ie)=freetr
           freetr = ie
           ie =  ie1
           goto 10
         elseif(reft(ie).gt.0) then
c          tracer de l'element ie
c          on  marque l'element
           work(ie)=isd
c          calcule des coordonnes des 3 sommets du triangle
c          on verifie si il a il a tracer quelque chose
           ltrace=.false.
           do 15 i=1,3
            at=nsea(i+3,ie)
            if(at.gt.0) then
              if(work(at/8).ne.isd) ltrace=.true.
            else
              if(work(nbt-at).ne.isd) ltrace=.true.
            endif
15         continue
           if(ltrace) then
c            il a y quel chose a tracer
             if(notrf) then
               do 20 i =1,3
                if(nsea(i,ie).gt.nbs.or.nsea(i,ie).le.0) then
                  print *,'l element foutue ',ie ,' s= '
     +                   ,(nsea(j,ie),j=1,3)
                  goto 90
                endif
                do 20 j =1,2
                 q(j,i)=cr(j,nsea(i,ie))
20             continue
             else
               do 40 i=1,3
                do 40 j=1,2
                 q(j,i)=   trfsd(j,1,isd)*cr(1,nsea(i,ie))
     +                   + trfsd(j,2,isd)*cr(2,nsea(i,ie))
     +                   + trfsd(j,3,isd)
40             continue
             endif
             det = (cr(1,nsea(2,ie))-cr(1,nsea(1,ie)))
     +            *(cr(2,nsea(3,ie))-cr(2,nsea(1,ie)))
     +          -  (cr(2,nsea(2,ie))-cr(2,nsea(1,ie)))
     +            *(cr(1,nsea(3,ie))-cr(1,nsea(1,ie)))
             if(det.gt.0.) then
              xmin= min(q(1,1),q(1,2),q(1,3))
              xmax= max(q(1,1),q(1,2),q(1,3))
              ymin= min(q(2,1),q(2,2),q(2,3))
              ymax= max(q(2,1),q(2,2),q(2,3))
              msqoto(1) = min(xmin,msqoto(1))
              msqoto(2) = max(xmax,msqoto(2))
              msqoto(3) = min(ymin,msqoto(3))
              msqoto(4) = max(ymax,msqoto(4))
              if(xmin.ge.masque(2).or.xmax.le.masque(1)
     +          .or.ymin.ge.masque(4).or.ymax.le.masque(3)) then
              else
                j = 3
                do 50 i=1,3
                 at=nsea(j+3,ie)
                 if(at.lt.0) then
                   if(work(nbt-at).ne.isd) then
                     call draw3(0)
                     bda= abs(refa(-at ))
                     if(bda.eq.0) then
                      coula = cou1rf(0)
                     else
                      coula = cou1rf(nuref(gauche,bda))
                     endif
                     if(sdorgi) then
                       if(fissur(bda)) then
                         call thick(mince)
                         call draw3(3)
                        else
                         work(nbt-at)=isd
                         call thick(epais)
                       endif
                     else
                       if(opt.eq.1) coula = fond
                     endif
                     call ligh3(-1,-1,coula)
                     call mov2to(q(1,j),q(2,j))
                     call lin2to(q(1,i),q(2,i))
                     k = abs(refa(-at))
                     if(k.gt.0) then
                       if(work(nbt+nba+k).eq.0) then
                         work(nbt+nba+k)=1
                         call drawad(k,0)
                       endif
                     endif
                     call ligh3(-1,-1,coulsd)
                     call draw3(typet)
                     call thick(mince)
                   endif
                 else
                   at = at/8
                   if(work(at).ne.isd) then
                     if(apavue(ie).ne.j) then
                       call mov2to(q(1,j),q(2,j))
                       call lin2to(q(1,i),q(2,i))
                     endif
                   endif
                 endif
                 j = i
50              continue
                if(mkelem) then
                  if(.not.emshge(ie).and.optdrw.ne.1) then
                    call drw3tx(.2,0.,0)
                    call txt2d ('0',1,(q(1,1)+q(1,2)+q(1,3))/3.
     +                             ,(q(2,1)+q(2,2)+q(2,3))/3.)
                  endif
                endif
c               dessin des sommets references
                do 52 i=1,3
                 k = abs(refs(nsea(i,ie)))
                 if(k.ne.0) then
                   if(fissur(k)) then
c----------------------- cas  des fissures -----------------------------
                     if(work(nbt+nba+k).eq.0) then
                       work(nbt+nba+k)=1
                       if(bd(0,k).eq.point) then
c                        le sommet est fissure
c                        on trace le numero de  reference               
                         couls=cou1rf(nuref(gauche,k))
                         if(opt.eq.1) couls = fond
                         call ligh3(-1,-1,couls)
                         call strint (nuref(gauche,k),ch7,i7)
                         xx  = (q(1,1)+q(1,2)+q(1,3))/3. - q(1,i)
                         yy  = (q(2,1)+q(2,2)+q(2,3))/3. - q(2,i)
                         if(xx.lt.0) then
                           xx = 1
                         else 
                           xx = 0
                         endif
                         if(yy.lt.0) then
                           yy = 1
                         else 
                           yy = 0
                         endif
                         call ctrtxt(xx,yy)
                         call drw3tx(.25,0.,0)
                         if(optdrw.ne.1) 
     +                         call txt2d ('{'//ch7(:i7)//'}',i7+2
     +                         ,(q(1,1)+q(1,2)+q(1,3)+2*q(1,i))/5.  
     +                         ,(q(2,1)+q(2,2)+q(2,3)+2*q(2,i))/5.)
                         call ligh3(-1,-1,coulsd)
                         call ctrtxt(0.,0.)
                       else
                         if(opt.ne.1) call drawad (k,0)
                       endif
                     endif
                   else
c                    on ne marque que les sommets originaux(non fissure)
                     if(bd(0,k).eq.point) then
                       couls=cou1rf(nuref(gauche,k))
                       if(opt.eq.1) couls = fond
                       call ligh3(-1,-1,couls)
                       call drw3tx(.3,0.,0)
                       if (optdrw.ne.1) call txt2d('*',1,q(1,i),q(2,i))
                       if(work(nbt+nba+k).eq.0) then
                         work(nbt+nba+k)=1
                         if (optdrw.ne.1) call noeud2 (k,0)
                       endif
                       call ligh3(-1,-1,coulsd)
                     endif
                   endif
                 endif
52              continue
                if(.not.trrft
     +             .and.xmin.ge.masque(1).and.xmax.le.masque(2)
     +             .and.ymin.ge.masque(3).and.ymax.le.masque(4)) then
                  trrft = .true.
                  if(refsd(isd).ne.0) then
                    call thick(epais)
                    hh = max(xmax-xmin,ymax-ymin)
                    call strint (refsd(isd),ch7,i7)
                    call drw3tx(max(hh * echel / max(2,i7),.5),0.,0)
                    if(optdrw.ne.1) 
     +                call txt2d (ch7(:i7),i7,xmin+hh*.1,ymin+hh*.1)
                    call thick(mince)
                  endif
                endif
              endif
             else
               print *,' element negatif : ',ie ,(nsea(i,ie),i=1,6)
               call ligh3(-1,-1,pafond)
               call debfac(0)
                call mov2to(q(1,3),q(2,3))
                do 60 i=1,3
                 call lin2to(q(1,i),q(2,i))
60              continue
               call finfac
               call ligh3(-1,-1,coulsd)
              endif
            endif
90          iep = ie
            ie=reft(iep)
            goto 10
         endif
       endif
100   continue
      call thick(mince)
      call ligh3(-1,-1,pafond)
      call draw3(0)
      if(msqoto(1).gt.msqoto(2).or.msqoto(3).gt.msqoto(4))then
c       on n'a pas trouve d'elements a tracer, on garde l'ancien masque
        msqoto(1)=masque(1)
        msqoto(2)=masque(2)
        msqoto(3)=masque(3)
        msqoto(4)=masque(4)
      endif
      call commen('FIN DRWMSH')
      end
