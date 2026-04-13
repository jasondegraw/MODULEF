      integer function appli3(act)
      integer act
c
      save
c
c     actions de application 3 (menu 7) (au dessus)
c     grammaire : appli3.grammaire (subroutine : lire regles = lireg6)
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c
c4       integer debutg,sizpil,ppile,pile(64)
      integer i,j,k,err,tout
 
      integer mxltr,mxppxy
      parameter (mxltr= 100,mxppxy=64)
      integer lsttri(mxltr),ntri,ptsom,pttri,ptssd
 
      character*80 buf*132
      integer ie,sgntrf,ppxy,p3(3),isd,jsd,nbsd1,ibd
      integer isd1,isd2,iop
      real dist,det,xxx,yyy,xy(2,mxppxy),alpha,reel,aaa
      logical erreur
      double precision trf(3,3),trfuni(3,3),dtrf
 
      integer  sens,rfsomm,rfaret
      logical emshge
      external sens,rfsomm,rfaret,emshge,acurxy
      real acurxy
      
c     case marquee,numero menu
      integer mkcas1,mkcas2,numn
      parameter (numn=7)
 
      data p3/2,3,1/
      data trfuni /1.d0,0.d0,0.d0,
     +             0.d0,1.d0,0.d0,
     +             0.d0,0.d0,1.d0/
c
c      print*,'appli3: action=',act,nbs,nbt,nbsd,freetr
      appli3=0
      if(act.eq.0)then
c       action vide
        return
      elseif(act.lt.0)then
        print*,'initialisation de appli3'
c4        debutg=1
c4        sizpil=64
          mkcas1=0
          mkcas2=0
         appli=apli3
         do 1001 i=4,mxmenu-2
           acmenu(i)=.false.
1001      continue
         acmenu(7)=.true.
c      print*,'gene:fmenu7=',fmenu(1,7),fmenu(2,7),fmenu(3,7),fmenu(4,7)
         call noirci(fmenu(1,7))
         call demkmn(7)
         call afmenu(7)
         calcu=0
         write (buf,2299) nbs,nbtria,nbquad,nbsd,nba
         call scrtch(buf)
c4       i=analx(action,0)
         return
      elseif(act.eq.999)then
c4       action speciale d'appel du niveau superieur si il existe
c4       i=analx(action,vlmenu)
c4       return
      endif
      if(nbt.eq.0) freetr = 0
c      print*,'appli3 action=',act
      goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22
     +    ,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40
     +    ),act
      write(buf,'(''appli3, action erronnee:='',i6)')act
      call scrtch(buf)
      return
c-----------------------------------------------------------------------
1     continue
c       print*,act,':  pas compris'
          call scrtch('On n''a rien compris!')                          #FR
C         call scrtch('We do not understand!')                          #GB
        call menumk(numn,mkcas1,unmark)
        call menumk(numn,mkcas2,unmark)
        return
c-----------------------------------------------------------------------
2     continue
c       print*,act,': init'
        erreur = .false.
        ppxy = 0
        sgntrf = 1
        do 210 i=1,nbsdmx
         sd(2,i)=0
210     continue
        do 220 i=1,3
         do 220 j=1,3
220       trf(j,i)=trfuni(j,i)
        call menumk(numn,mkcas1,unmark)
        call menumk(numn,mkcas2,unmark)
        tout = 0
      return
c-----------------------------------------------------------------------
3     continue
c      tout
       tout = 1
      return
c-----------------------------------------------------------------------
4     continue
c       regulariser
        call emshrg (tout)
        if(tout.eq.1) then
          call menumk(numn,mkcas2,unmark)
        endif
        tout = 0
      return
c-----------------------------------------------------------------------
5     continue
c      delaunay
       if(tout.eq.0) then
         if(adrtri.eq.0) then
            call scrtch('vous n''avez rien designer')                   #FR
C           call scrtch('you  pick  nothing ')                          #GB
           return
         endif
         if(ptorsd(adrssd).ne.adrssd) then
           call scrtch('on ne peut optimiser que dans un sous'
     +               //' domaine original')
           return
         endif
       endif
       if(vlmenu.eq.triang) then
c        print *,' optimisation de ',adrtri
         call emshot (cr,nsea,apavue,areadj,adrtri,4,nbs,50,err)
         call emshot (cr,nsea,apavue,areadj,adrtri,5,nbs,50,err)
         call emshot (cr,nsea,apavue,areadj,adrtri,6,nbs,50,err)
       elseif(vlmenu.eq.sousdo.or.tout.eq.1) then
         if(tout.eq.1) then
          isd1=1
          isd2=nbsd
         else
          isd1=adrssd
          isd2=adrssd
         endif
         do 520 isd =isd1,isd2
          if(ptorsd(isd).ne.isd) goto 520
          iop = 50
          if(refsd(isd).eq.videsd) iop=0
          i = tetsd(ptorsd(isd))
510       continue
          if(i.ne.finsd) then
            if(nsea(1,i).gt.0) then
              call emshot (cr,nsea,apavue,areadj,i,4,nbs,iop,err)
              call emshot (cr,nsea,apavue,areadj,i,5,nbs,iop,err)
              call emshot (cr,nsea,apavue,areadj,i,6,nbs,iop,err)
            endif
            i=reft(i)
           goto 510
          endif
520      continue
       endif
       tout = 0
       return
c-----------------------------------------------------------------------
6      continue
c      addpoint  -----------
c       print*,'appli3: add point: adrtri=',adrtri,' adrssd=',adrssd
c       print*,'                   ptorsd=',ptorsd(adrssd)
       if(nbs.lt.nbpmx.and.adrtri.ne.0) then
         if(ptorsd(adrssd).ne.adrssd) then
           call scrtch('on ne peut ajouter des points que dans un sous'
     +                //' domaine original')
           return
         endif
         det = (cr(1,nsea(2,adrtri))-cr(1,nsea(1,adrtri)))
     +        *(cr(2,nsea(3,adrtri))-cr(2,nsea(1,adrtri)))
     +      -  (cr(2,nsea(2,adrtri))-cr(2,nsea(1,adrtri)))
     +        *(cr(1,nsea(3,adrtri))-cr(1,nsea(1,adrtri)))
         do 610 i=1,3
          dist=(cr(1,nsea(i,adrtri))-x)**2+(cr(2,nsea(i,adrtri))-y)**2
          if(dist*100.lt.det) then
            call scrtch('le point est trop pres d''un sommet ')
            return
          endif
610      continue
         if(nbs.ge.nbpmx) then
           print *,'appli3.addpoint:trop de sommets generes '
           call scrtch('appli3.addpoint:trop de sommets generes')
           return
         endif
         nbs = nbs + 1
         cr(1,nbs)=x
         cr(2,nbs)=y
         refs(nbs)=0
         abcurv(nbs) = 0.
         nsorig(nbs)=nbs
c         print *,' add point x,y',x,y,' t ',adrtri,nbs,freetr,nbt
         call emshtr (adrtri,50)
         call emshap (adrtri,nbs,cr,nsea,reft,apavue,areadj,freetr
     +               ,nbt,nbs,cosmnt,cosmxt,50,err)
         nbtria = nbtria + 2
       endif
      return
c-----------------------------------------------------------------------
7     continue
c     bouger un point
       if(ptsom.ne.0) then
         if(ptorsd(ptssd).ne.ptssd) then
           call scrtch('on ne peut bouger qu''un sommet d''un sous'
     +                //' domaine original')
           return
         endif
         xxx = cr(1,ptsom)
         yyy = cr(2,ptsom)
         if(refs(ptsom).eq.0) then
           cr(1,ptsom) = x
           cr(2,ptsom) = y
           aaa = 0
         elseif(bgptf) then
           aaa = acurxy(refs(ptsom),x,y,cr(1,ptsom),cr(2,ptsom))
           if(aaa.eq.0.or.aaa.eq.1.) then
               call scrtch('on ne bouge pas ce point;  l''abcisse'
     +                    //' curviligne = 0 ou 1 (point extreme)')
               cr(1,ptsom) = xxx
               cr(2,ptsom) = yyy
               return
           endif
         else
           call scrtch('on ne bouge pas les points frontiere'
     +               //' de sous domaines ')
         endif
           do 710 i=1,ntri
             if(.not.emshge(lsttri(i))) then
               call scrtch('on ne bouge pas le point'
     +                   //',car on genererait un element mauvais')
               cr(1,ptsom) = xxx
               cr(2,ptsom) = yyy
               return
             endif
710        continue
           abcurv(ptsom)=aaa
cold         else
cold           call scrtch('on ne bouge pas les points frontiere'
cold     &               //' de sous domaines')
cold           return
cold         endif
       endif
       return
c-----------------------------------------------------------------------
8     continue
c     save_sommet
      ptsom = adrsom
      pttri = adrtri
      ptssd = adrssd
      return
c-----------------------------------------------------------------------
9     continue
c     suprimer un sommets
      if(ptsom.ne.0) then
        if(ptorsd(adrssd).ne.adrssd) then
          call scrtch('on ne peut supprimer des points que dans un sous'
     +              //' domaine original')
          return
        endif
        if(refs(ptsom).eq.0) then
          do 9010 i=1,ntri
            call emshtr (lsttri(i),50)
9010      continue
          call  emshsu(cr,nbs,nsea,reft,apavue,areadj,nbt,freetr
     +                ,lsttri,ntri,ptsom,50,err)
          refs(ptsom)=videsd
          nbtria = nbtria - 2
        else
          call scrtch('on ne supprime pas les points frontiere'
     +              //' de sous domaines')
        endif
      endif
      return
c-----------------------------------------------------------------------
10    continue
c     list_triangle_point
      ptsom = adrsom
      pttri = adrtri
      ptssd = adrssd
      call lstrgl (lsttri,mxltr,ntri,ptsom,pttri)
      return
c-----------------------------------------------------------------------
11    continue
       do 1110 i=1,ntri
        if(lsttri(i).gt.0) then
          call mshdwe (lsttri(i))
        endif
1110   continue
       return
c-----------------------------------------------------------------------
c    renumeroter
12    continue
      call ygibbs
      return
c-----------------------------------------------------------------------
13    continue
c     supprimer sous_domaine
      if(adrssd.ne.0) then
         call drwmsh (adrssd,1)
         refsd(adrssd)=videsd
      endif
      return
c-----------------------------------------------------------------------
14    continue
c     afficher
      call noirci(fentre)
      call affich
      return
c-----------------------------------------------------------------------
15    continue
c     transformer
      if(erreur) then
         call scrtch('transformation, il y a eu UNE ERREUR :'
     +            //' on ne fait rien')
         return
      endif
c        print *,'adrssd=',adrssd,'  trf =',trf
c        print *,' nbsd =',nbsd,' -- signe trf =',sgntrf
         nbsd1 = nbsd
         dtrf =0.
         do 1501 i=1,3
          do 1501 j=1,3
           dtrf = max(dtrf,min(abs(trf(i,j)-trfuni(i,j)),abs(trf(i,j))))
1501      continue
         if(dtrf.le.0.01) then
            call scrtch('transformation identite ou nulle'
     +              //' on ne fait rien')
            print *,'dtrf=',dtrf,' trf=',trf
            return
         endif 
         if(tout.ne.0) then
           k = 0
           do 1505 i=1,nbsd
            if(refsd(i).ne.videsd) then
c              print *,'tout=',tout,',i=',i,',ptorsd=',ptorsd(i)
              if(ptorsd(i).eq.i.or.tout.ne.2) then
                sd(2,i)=1
                k = k + 1
              endif
            endif
1505       continue
           print *,' transforme de tout ou des originaux =',tout,nbsd
           print *,' nombre de sous domaines a transformer ',k
           print *,'--------------------------------------------------'
           tout = 0
         elseif(adrssd.gt.0.and.tout.eq.0) then
           sd(2,adrssd)=1
           if(sd(2,adrssd).eq.2) then
              call scrtch('on a deja transforme ce sous domaine')
              return
           endif
         else
           tout = 0
           call scrtch('probleme designation sous domaine')
           return
         endif
         nbsd1 = nbsd
         do 1570 jsd=1,nbsd1
          if(sd(2,jsd).eq.1) then
            do 1510 i=1,nbsd
              if(refsd(i).eq.videsd.and.tetsd(i).eq.finsd) then
                isd=i
                goto 1520
              endif
1510        continue
            if(nbsd.lt.nbsdmx) then
              nbsd = nbsd +1
              isd  = nbsd
            else
              call scrtch('trop de sous-domaines generes')
              return
            endif
1520        continue
c            print *,'transforme: ssd genere: isd :',isd
            do 1560 j=1,3
             do 1550 i=1,3
              trfsd(i,j,isd) = trfsd(i,j,jsd)
1550         continue
1560        continue
            call cmp2d (trfsd(1,1,isd),trf)
            strfsd(isd) = strfsd(jsd)*sgntrf
            ptorsd(isd) = ptorsd(jsd)
            tetsd(isd)  = tetsd(jsd)
            refsd(isd)  = refsd(jsd)
            sd(1,isd)=0
            sd(2,isd)=0
            sd(2,jsd)=2
            call drwmsh (isd,0)
          endif
1570     continue
       return
c-----------------------------------------------------------------------
16     continue
c      originaux
       tout = 2
       return
c-----------------------------------------------------------------------
17     continue
c      rotation
        if(ppxy.gt.0) then
          alpha= numer*pi/180
c          print *,' rotation de ',alpha,' radiants autour de '
c     &           ,(xy(i,ppxy),i=1,2)
          call rot2d(trf,alpha,xy(1,ppxy),xy(2,ppxy))
          ppxy = ppxy -1
        else
          erreur = .true.
          print *,' ERREUR rotation pas de point '
        endif
       return
c-----------------------------------------------------------------------
18     continue
c      translation
         if(ppxy.ge.2) then
          call trl2d (trf,xy(1,ppxy)-xy(1,ppxy-1)
     +                   ,xy(2,ppxy)-xy(2,ppxy-1) )
          ppxy = ppxy -2
         else
          erreur=.true.
         endif
       return
c-----------------------------------------------------------------------
c      symetrie
19     continue
        if(ppxy.ge.2) then
          if (max(abs( xy(1,ppxy) - xy(1,ppxy-1))
     +           ,abs( xy(2,ppxy) - xy(2,ppxy-1)) ).lt.1.e-20) then
            call scrtch('symetrie:vous avez designe les memes points')
            erreur=.true.
          else
            alpha=atan2 ( xy(2,ppxy) - xy(2,ppxy-1)
     +                   ,xy(1,ppxy) - xy(1,ppxy-1) )
            call trl2d (trf,-xy(1,ppxy),-xy(2,ppxy))
            call rot2d(trf,-alpha,0.,0.)
            do 1910 i=1,3
             trf(2,i)=-trf(2,i)
1910        continue
            call rot2d(trf, alpha,0.,0.)
            call trl2d (trf,xy(1,ppxy),xy(2,ppxy))
            sgntrf = -sgntrf
            ppxy = ppxy -2
          endif
        else
          erreur=.true.
        endif
       return
c-----------------------------------------------------------------------
c      homothetie
20     continue
       if(ppxy.gt.0) then
         call trl2d (trf,-xy(1,ppxy),-xy(2,ppxy))
         if(abs(numer).lt.1.e-20) then
           erreur =.true.
           return
         endif
         do 2010 i=1,2
          do 2010 j=1,3
           trf(i,j)=trf(i,j)*numer
2010     continue
         call trl2d (trf,xy(1,ppxy),xy(2,ppxy))
         ppxy = ppxy -1
       else
         erreur = .true.
       endif
       return
c-----------------------------------------------------------------------
c      push_coor
21     continue
       if(vlmenu.eq.sommet) then
         ppxy=ppxy+1
         xy(1,ppxy) =  trfsd(1,1,adrssd)*cr(1,adrsom)
     +                 + trfsd(1,2,adrssd)*cr(2,adrsom)
     +                 + trfsd(1,3,adrssd)
         xy(2,ppxy) =  trfsd(2,1,adrssd)*cr(1,adrsom)
     +                 + trfsd(2,2,adrssd)*cr(2,adrsom)
     +                 + trfsd(2,3,adrssd)
       elseif(vlmenu.eq.coord) then
         ppxy=ppxy+1
         xy(1,ppxy)=x
         xy(2,ppxy)=y
       elseif(vlmenu.eq.arete) then
         i= -nsea(adrare,adrtri)
         if(i.gt.0) then
           ppxy=ppxy+1
           xy(1,ppxy)=cr(1,aretbd(1,i))
           xy(2,ppxy)=cr(2,aretbd(1,i))
           ppxy=ppxy+1
           xy(1,ppxy)=cr(1,aretbd(2,i))
           xy(2,ppxy)=cr(2,aretbd(2,i))
         else
            erreur = .true.
            call scrtch('on ne peut transformer avec un arete '
     +                 //'non frontiere')
         endif
       elseif(adr.ne.0) then
         if(bd(0,adr).eq.segmen) then
           ppxy=ppxy+1
            xy(1,ppxy)=bd(1,adr)
            xy(2,ppxy)=bd(2,adr)
           ppxy=ppxy+1
            xy(1,ppxy)=bd(3,adr)
            xy(2,ppxy)=bd(4,adr)
         elseif(bd(0,adr).eq.arc.or.bd(0,adr).gt.point) then
           ppxy=ppxy+1
            xy(1,ppxy)=bd(1,adr)
            xy(2,ppxy)=bd(2,adr)
         else
          call scrtch('on ne peut transformer avec cet element de bd')
          erreur=.true.
         endif
       else
        call scrtch('transformation: on n''a rien compris pb grammaire')
         print *,'appli3: action 21 push_coord: pb grammaire'
         erreur=.true.
       endif
       return
c-----------------------------------------------------------------------
c      evaluer
22     call evlmsh
2299   format('nb de sommets =',i6,'; nb de triangles =',i6
     +                            ,'; nb de quadrangles =',i6
     +        ,'; nb de sous domaines =',i4,'; nb d''aretes =',i5)
       write (buf,2299) nbsrft,nbtria,nbquad,nbsd,nba
       call scrtch(buf)
       call vbdmsh
       return
c-----------------------------------------------------------------------
c      modif ref arc ou seg ou spline
23     continue
       if(adr.ne.0) then
         call drawad (adr,-1)
         if(fissur(adr)) then
           nuref(sens(adr),adr)=numer
         else
           nuref(gauche,adr)=numer
           nuref(droit,adr)=numer
         endif
         call drawad (adr, 1)
       else
         call scrtch('Vous n''avez rien designe ')
       endif
       return
c-----------------------------------------------------------------------
c      modif ref sous domaine
24     continue
       if(adrssd.ne.0) then
         call drwmsh (adrssd,1)
         refsd(adrssd)=numer
         call drwmsh (adrssd,0)
       else
         call scrtch('Vous n''avez rien designe ')
       endif
       return
c-----------------------------------------------------------------------
c      modif ref sommet
25     continue
       ibd = refs(adrsom)
c appele par modif ref arete
2590   continue
       if(ibd.ne.0) then
         call drawad (abs(ibd),-1)
         if(fissur(abs(ibd)))then
           if(ibd.gt.0)then
             nuref(gauche, ibd) = numer
           else
             nuref(droit ,-ibd) = numer
           endif
         else
           nuref(gauche,abs(ibd)) = numer
           nuref(droit ,abs(ibd)) = numer
         endif
         call drawad (abs(ibd), 1)
       else
           call scrtch('on peut changer que les references '
     +               //'des frontieres internes ou externes')
       endif
       return
c-----------------------------------------------------------------------
c      fissure
26     continue
       call drawad (adr,-1)
       fissur(adr) = .not.fissur(adr)
       call mshfss (adr)
       call drawad (adr,1)
       return
c-----------------------------------------------------------------------
27     continue
c      mark1
       if(numenu.eq.numn)then
         call menumk(numn,mkcas1,unmark)
         call menumk(numn,mkcas2,unmark)
         mkcas1=nucase
         call menumk(numn,mkcas1,vmark)
       endif
       return
c-----------------------------------------------------------------------
28     continue
c      mark2
       if(numenu.eq.numn)then
         call menumk(numn,mkcas2,unmark)
         mkcas2=nucase
         call menumk(numn,mkcas2,vmark)
       endif
       return
c-----------------------------------------------------------------------
29     continue
c      retourner
       call emshrt(cr,nsea,apavue,areadj,adrtri,adrare,nbs,50,err)
       if(err.ne.0) call scrtch(' on ne peut retourner cette arete')
       return
c-----------------------------------------------------------------------
30     continue
c      modif ref arete
       i= nsea(adrare,adrtri)
       if(i.lt.0) then
        ibd = refa(-i)
        if(adrtri.eq.areadj(2,-i)/8) then
          ibd = -ibd
        endif
        goto 2590
       endif
       call scrtch('on ne peut modifer la reference '
     +           //'d''une arete interne')
       return
c-----------------------------------------------------------------------
c     un_mark2
31    continue
       call menumk(numn,mkcas2,unmark)
      return
c-----------------------------------------------------------------------
c     trianguler
32    continue
      if(vlmenu.eq.triang) then
        call emshtr (adrtri,50)
      else
        if(tout.ne.0) then
          tout = 0
          isd = 1
          jsd = nbsd
        elseif(vlmenu.eq.sousdo) then
          isd = adrssd
          jsd = adrssd
          call drwmsh (adrssd,1)
        else
          print *,'appli3: trianguler : pb grammaire'
          return
        endif
        do 3220 i = isd,jsd
         ie = tetsd(ptorsd(i))
3210     continue
         if(ie.ne.finsd) then
           if(nsea(1,ie).gt.0) then
             call emshtr (ie,0)
           endif
           ie  = reft(ie)
           goto 3210
         endif
3220    continue
        if(vlmenu.eq.sousdo)  then
           call drwmsh (adrssd,0)
        else
          call noirci(fentre)
          call affich
        endif
      endif
      return
c-----------------------------------------------------------------------
c     quadranguler
33    continue
      print *,'quadranguler :vlmenu,adrtri,adrare',vlmenu,adrtri,adrare
      if(vlmenu.eq.arete) then
        call  emshqa (adrare,adrtri,50,err)
      elseif(vlmenu.eq.triang) then
        call  emshqa (0,adrtri,50,err)
      elseif(vlmenu.eq.sousdo) then
        call emshqq (adrtri,50,err)
      else
        if(tout.ne.0) then
          call emshqq (0,50,err)
        endif
        tout = 0
      endif
      return
c-----------------------------------------------------------------------
c    set_angle_min_t
34    continue
      reel = cos(min(59.,max(1.,numer))*pi/180)
      if(reel.gt.cosmxt) then
       cosmnt = reel
       call afetat
      else
       call scrtch (' angle min > angle max : on ne fait rien')
      endif
      print *, 'cosmnt =',cosmnt,', cosmxt =',cosmxt
      return
c-----------------------------------------------------------------------
c    set_angle_max_t
35    continue
      reel = cos(min(179.,max(61.,numer))*pi/180)
      if(reel.lt.cosmnt) then
       cosmxt = reel
       call afetat
      else
       call scrtch (' angle min < angle max : on ne fait rien')
      endif
      print *, 'cosmnt =',cosmnt,', cosmxt =',cosmxt
      return
c-----------------------------------------------------------------------
c    set_angle_min_q
36    continue
      reel = cos(min(91.,max(1.,numer))*pi/180)
      if(reel.gt.cosmxq) then
       cosmnq = reel
       call afetat
      else
       call scrtch (' angle min > angle max : on ne fait rien')
      endif
      print *, 'cosmnq =',cosmnq,', cosmxq =',cosmxq
      return
c-----------------------------------------------------------------------
c    set_angle_max_q
37    continue
      reel = cos(min(179.,max(91.,numer))*pi/180)
      if(reel.lt.cosmnq) then
       cosmxq = reel
       call afetat
      else
       call scrtch (' angle min < angle max : on ne fait rien')
      endif
      print *, 'cosmnq =',cosmnq,', cosmxq =',cosmxq
      return
c-----------------------------------------------------------------------
c     flag de trace de marquage des element mauvais
38    continue
      mkelem = .not. mkelem
      call afetat
      return 
c-----------------------------------------------------------------------
39    continue
      bgptf = .not.bgptf
      if(bgptf) then
        call scrtch(' on peut bouger les sommets frontieres')
      else
        call scrtch(' on ne peut pas  bouger les sommets frontieres')
      endif
      call afetat
      return
c-----------------------------------------------------------------------
40    continue
      nextrm = 0
      adrtri=tproch(x,y)
      adrsom = sproch(x,y)
c      print*,'      x=',x,' y=',y,' adrtri=',adrtri,' adrsom=',adrsom
      return
c------------------------  fin niveau 3  application 3 ----------------
      end
