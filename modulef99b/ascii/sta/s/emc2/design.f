      integer function design(act)
      integer act
c
      save
c
c     actions de designation (menu 1) (en bas)
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c     pour gestion de l'ecran
      external anal1,gecran
      integer  anal1,gecran
c      integer pile(64),debutg,sizpil,ppile
 
c     pour calculette
      external calcul
      integer  calcul
 
      external proche
      real proche
      external sproch,tproch,aproch
      integer sproch,tproch,aproch
 
c      type clique   (p_tab|p_xy| p | d | c | a |s)
       integer typele
       integer numn,nivsup
       real dist,dx,dy,x1,y1,x2,y2,sinus,cosinu
       integer i,io
       logical bool,bool1
 
c      cases marquees: mkele pour p d c a s tablette xy qlconq
c                      mkpar pour +proche exterm centre milieu
c                      mkint pour intersection
       integer mkint,mkmint
       character*80 buf
 
c     piles pour intersection
      integer ptpil,ppmenu(2),ppadr(16)
      real ppx(2),ppy(2)
      real stack(0:5,2)
      integer nbsol,nfbd
      real res(0:5,16),xx
      real minr,maxr
      integer mini,maxi
 
 
c
c
       design=vrais
c------------------------------------------------------------
       goto(1,2,3,4,5,6,7,8,9,10,11,12,13),act
c------------------------------------------------------------
       if(act.eq.0)then
c        action vide
       elseif(act.lt.0)then
         print*,'INITIALISATION DE DESIGNATION'
c        pour gecran
c-old         ppile=1
c-old         pile(ppile)=1
c-old         debutg=1
c-old         sizpil=64
 
c        init de calculette
         design=calcul(act)
c        on est a priori en pt_tablette du menu construction
c        initi des type a designe
         call mkdesi (typele,cnstrn,-1)
         call mkdesi (typele,cnstrn,ptabl)
         numn=1
         nivsup=4
c        on met a priori l'axe horizontal
         i=1
         bd(0,i)=droite
         bd(1,i)=0.
         bd(2,i)=1.
         bd(3,i)=0.
c        on met a priori l'axe vertical
         i=i+1
         bd(0,i)=droite
         bd(1,i)=1.
         bd(2,i)=0.
         bd(3,i)=0.
         ptbd=2
         call affich
         i=anal1(gecran,0)
       elseif(act.ge.300.and.act.le.399) then
c        predicat utilisateur
         if(vlmenu.eq.act) then
           design=vrais
         else
           design=faux
         endif
       elseif(act.eq.999)then
c        action speciale d'appel du niveau superieur (1) gecran
         call fentr2(fentre(1),fentre(2),fentre(3),fentre(4))
         call masqu2(masque(1),masque(2),masque(3),masque(4))
         i=anal1(gecran,vlmenu)
c        i=anal1(pile,debutg,gecran,sizpil,ppile,lireg1,vlmenu)
       elseif(act.ge.1000) then
        design=calcul(act-1000)
       else
         call scrtch('DESIGNATION:ERREUR SYSTEME,ACTION ERRONNEE')
         print*,'ERREUR:DESIGNATION,ACTION ERRONNEE',act
       endif
       return
 
1      continue
c        set_type_et_contrainte
         call mkdesi(typele,cnstrn,vlmenu)
         return
2      continue
          call scrtch('PAS COMPRIS')                                    #FR
C         call scrtch('not understand')                                 #GB
         return
 
3     continue
c        push empile le resultat de coord
         ptpil=min(ptpil+1,2)
         ppmenu(ptpil)=vlmenu
         ppx(ptpil)=x
         ppy(ptpil)=y
         ppadr(ptpil)=adr
         stack(0,ptpil)=vide
         if(ppmenu(ptpil).eq.a)then
c          on empile le cercle qui le sous tend
           stack(0,ptpil)=sqrt( (bd(1,adr)-bd(3,adr))**2 +
     +                           (bd(2,adr)-bd(4,adr))**2)
           stack(1,ptpil)=bd(1,adr)
           stack(2,ptpil)=bd(2,adr)
         elseif(ppmenu(ptpil).eq.s)then
c          on empile la droite qui le supporte
           res(0,1)=0.
           res(1,1)=bd(1,adr)
           res(2,1)=bd(2,adr)
           res(0,2)=0.
           res(1,2)=bd(3,adr)
           res(2,2)=bd(4,adr)
           call drp1p2(stack(0,ptpil),res(0,1),res(0,2))
         elseif(adr.ne.nul)then
c          on empile l'element
           do 1701 i=0,5
             stack(i,ptpil)=bd(i,adr)
1701       continue
         else
c          on empile les coordonnees
           stack(0,ptpil)=point
           stack(1,ptpil)=x
           stack(0,ptpil)=y
         endif
         return
 
4     continue
c        init_intersection
         ptpil=0
         mkint  = nucase
         mkmint = numenu
         call menumk(numenu,mkint,vmark)
c            on se met en +_proche
         call mkdesi(typele,cnstrn,plupro)
         return
 
5     continue
c        coord on a recuperer x,y
         vlmenu=typele
         nextrm = 0
c         print*,'design:typele=',typele
         if(typele.eq.sommet)then
           adrsom = sproch(x1,y1)
           if(adrsom.eq.nul) then
             design=faux
             return
           endif
         elseif(typele.eq.arete)then
           adrare = aproch(x1,y1)
           if(adrare.eq.nul) then
             design=faux
             return
           endif
         elseif(typele.eq.triang.or.typele.eq.sousdo)then
           adrtri= tproch(x1,y1)
           if(adrtri.eq.nul) then
             design=faux
             return
           endif
         elseif(typele.eq.ptabl) then
           adr = nul
           bd(0,0) = point
           bd(1,0) = x
           bd(1,0) = y
           vlmenu = coord
         elseif(typele.eq.p)then
           dist=proche(vlmenu,x,y,adr)
           if(dist.eq.infini) then
             design=faux
             return
           endif
           x=bd(1,adr)
           y=bd(2,adr)
         else
           dist=proche(vlmenu,x,y,adr)
           if(dist.eq.infini) then
             design=faux
             return
           endif
         endif
         if(cnstrn.eq.plupro) then
c          pas de contraintes
c           print*,'design:retourne:cnstrn=',cnstrn,' adr=',adr
c     +           ,' vlmenu=',vlmenu
           return
         elseif(cnstrn.eq.extrem)then
           if(vlmenu.eq.coord) then
           elseif(vlmenu.eq.p) then
           else
             if(vlmenu.eq.spl.or.vlmenu.eq.a.or.vlmenu.eq.s) then
               call extrm2(adr,x1,y1,x2,y2)
               if(   (x1-xdesig)**2+(y1-ydesig)**2
     +           .lt.(x2-xdesig)**2+(y2-ydesig)**2)then
                 nextrm = 1
                 x = x1
                 y = y1
               else
                 nextrm = 2
                 x = x2
                 y = y2
               endif
             else
               design=faux
               return
             endif
           endif
         elseif(cnstrn.eq.centre) then
           if(vlmenu.eq.coord)then
           elseif(vlmenu.eq.p) then
           elseif(vlmenu.eq.c.or.vlmenu.eq.a)then
             x=bd(1,adr)
             y=bd(2,adr)
           else
             design=faux
             return
           endif
         elseif(cnstrn.eq.milieu) then
           if(vlmenu.eq.coord)then
           elseif(vlmenu.eq.p) then
           elseif(vlmenu.eq.a)then
             dx=bd(3,adr)-bd(1,adr)
             dy=bd(4,adr)-bd(2,adr)
             sinus =sin(bd(5,adr)/2.)
             cosinu=cos(bd(5,adr)/2.)
             x=bd(1,adr)+dx*cosinu-dy*sinus
             y=bd(2,adr)+dx*sinus +dy*cosinu
           elseif(vlmenu.eq.s)then
             x=(bd(1,adr)+bd(3,adr))/2.
             y=(bd(2,adr)+bd(4,adr))/2.
           else
             design=faux
             return
           endif
         endif
         bd(0,0) = point
         bd(1,0) = x
         bd(1,0) = y
         vlmenu = coord
         return
 
6     continue
c        valeur
         call afcalc
         vlmenu=nu
         if(ptintr.ne.0)then
c           on est en interpretation
            io=ptintr
c           pour tromper innum  .... 
            ptintr=0  
            write(buf,'(g13.6)')numer
            call innum('Valeur courante:' // buf(1:13) //
     +                 ' Entrez la valeur!'
     +         ,numer,i,bool,1,0 ,mini,maxi,minr,maxr)
            ptintr=io
         endif
         return
 
7     continue
c        intersection des 2 elements en pile
         nbsol=0
         if(ppmenu(1).eq.spl.or.ppmenu(2).eq.spl)then
           call itspxx(res(0,1),stack(0,1),stack(0,2),nbsol,
     +       ppadr(1),ppadr(2),1)
         elseif(ppmenu(1).eq.p.or.ppmenu(1).eq.coord)then
           if(ppmenu(2).eq.p.or.ppmenu(2).eq.coord)then
c            cas embettant intersection de 2 points, on renvoie le milie
             res(0,1)=point
             res(1,1)=0.5*(stack(1,1)+stack(1,2))
             res(2,1)=0.5*(stack(2,1)+stack(2,2))
             nbsol=1
           elseif(ppmenu(2).eq.d.or.ppmenu(2).eq.s)then
c            pjpd
             call pjp1d(res(0,1),stack(0,1),stack(0,2),0.)
             nbsol=1
           elseif(ppmenu(2).eq.c.or.ppmenu(2).eq.a)then
c            pjpc
             call pjp1c1(res(0,1),stack(0,1),stack(0,2))
             nbsol=2
           endif
         elseif(ppmenu(1).eq.d.or.ppmenu(1).eq.s)then
           if(ppmenu(2).eq.coord)then
c            pjpd
             call pjp1d(res(0,1),stack(0,2),stack(0,1),0.)
             nbsol=1
           else
c            itcc
             call itc1c2(res(0,1),stack(0,1),stack(0,2))
             nbsol=2
           endif
         elseif(ppmenu(1).eq.c.or.ppmenu(1).eq.a)then
           if(ppmenu(2).eq.p.or.ppmenu(2).eq.coord)then
c            pjpc
             call pjp1c1(res(0,1),stack(0,2),stack(0,1))
             nbsol=2
           else
c            itcc
             call itc1c2(res(0,1),stack(0,1),stack(0,2))
             nbsol=2
           endif
         endif
         if(nbsol.ge.2)then
c          recherche la solution la plus proche du 2 iem point de design
           do 77 i=2,nbsol
             if((ppx(2)-res(1,1))**2+(ppy(2)-res(2,1))**2.gt.
     +         (ppx(2)-res(1,i))**2+(ppy(2)-res(2,i))**2)then
               res(1,1)=res(1,i)
               res(2,1)=res(2,i)
             endif
77         continue
         endif
         if(res(0,1).ne.point)then
           vlmenu=ppmenu(2)
           adr=ppadr(2)
           x=ppx(2)
           y=ppy(2)
         else
           x=res(1,1)
           y=res(2,1)
           adr=nul
           vlmenu=coord
           vlmenu=coord
         endif
         return
 
8     continue
c         [new_menu_designe]
        call mkdesi (typele,cnstrn,0)
        return
 
9     continue
c       on unmark la case intersection
        call menumk(mkmint,mkint,unmark)
        return
 
10      continue
c        lire_x
         xx=numer
         return
 
11     continue
c        lire_y
         if(ptintr.ne.0)then
c           on est en interpretation
            io=ptintr
c           pour tromper innum  .... 
            ptintr=0 
            call innum('Entrez X!',x,i,bool
     +                ,1,0,mini,maxi,minr,maxr)
            call innum('Entrez Y!',y,i,bool
     +                ,1,0,mini,maxi,minr,maxr)
            ptintr=io
         else
           y=numer
           x=xx
         endif
         adr = nul
         bd(0,0) = point
         bd(1,0) = x
         bd(1,0) = y
         xdesig=x
         ydesig=y
         vlmenu=coord
         cnstrn = plupro
c         print*,'lirexy: x,y',x,y
         return
 
12     continue
        call scrtch('MAUVAISE DESIGNATION, RECOMMENCEZ!')               #FR
C       call scrtch('BAD PICK, RETRY!!')                                #GB
       return
 
13    continue
c       print*,'lire_file avec des x,y dedant'
c       demande du nom du fichier
         call intext('Nom du fichier de lecture des X,Y:'               #FR
C        call intext(' X,Y file name:'                                  #GB
     +       ,80,buf,i)
        if(i.eq.0)then
           call scrtch('Nom vide => on abandonne ')                     #FR
C          call scrtch('Name empty => cancel ')                         #GB
          return
        else
         inquire (file=buf(1:i),exist=bool,opened=bool1)
         if(.not.bool)then
           call scrtch('Le fichier n''existe pas. Changez de nom!')
           goto 13
         elseif(bool1)then
           call scrtch('Le fichier est deja ouvert. Changez de nom!')
           goto 13
         endif
         if(fouvri(nfbd,buf(1:i),' ',0).ne.0)then
           call scrtch('Pb dans open de votre fichier. Changer de nom!')
           goto 13
         endif
        endif
c       lecture du fichier
1300     continue
         read(nfbd,*,err=1301,end=1301)x,y
         xdesig=x
         ydesig=y
         numer=y
         adr = nul
         bd(0,0) = point
         bd(1,0) = x
         bd(1,0) = y
         vlmenu=coord
         cnstrn = plupro
c        action speciale d'appel du niveau superieur (1) gecran
         call fentr2(fentre(1),fentre(2),fentre(3),fentre(4))
         call masqu2(masque(1),masque(2),masque(3),masque(4))
         i=anal1(gecran,vlmenu)
         if(i.ne.-1) i=anal1(gecran,0)
c        i=anal1(pile,debutg,gecran,sizpil,ppile,lireg1,vlmenu)
         goto 1300
1301    continue
        close(nfbd)
        call scrtch('Fin de la lecture du fichier')
      end
