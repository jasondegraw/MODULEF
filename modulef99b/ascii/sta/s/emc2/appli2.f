      integer function appli2(act)
      integer act
c
      save
c
c     actions de application 2 (menu 6) (au dessus)
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c
c      external anal4,monit,lireg4
c      integer anal4,monit,lireg4
c
c       integer pile(64),debutg,sizpil,ppile
 
      external pkcomp,pkdomn,longsp,ligne,lngelm
      integer  pkcomp,pkdomn,ligne
      real longsp,lngelm
      logical verifd,verift
      external verifd,verift
      external sens
      integer sens
 
      external refext,refelm,facbd,reselm,drawbd,dofiss,unfiss
 
c      stack = pile des entrees      (pointee par pstack)
c      padr  = pile des adresses des objets pointes (pointee par pstack)
       real stack(0:5,5)
       real xx1,xx2,yy1,yy2,dd1,dd2
c      axe
       real ax(0:5)
       integer pstack,label,padr(5),pt,pt1,pt2,i,j
     +        ,ptcomp,ptdomn
       integer pttbd,nuextr,adres2,nbn,compt1,compt2,comptc,count
       integer compt3,compt4
       integer linki(5),prem(5),der(5),preced(5),next(5)
       character*130 buf
       logical bool
c
c     case marquee,numero menu
      integer mkcas1,mkcas2,mkcas3,numn
 
       appli2=0
       if(act.eq.0)then
c        action vide
         return
       elseif(act.lt.0)then
         print*,'initialisation de preparation maillage'
c        on genere sur la sortie standart
         label=6
         pstack=0
         mkcas1=4
         mkcas2=2
         mkcas3=2
         numn=6
         appli=apli2
         do 901 i=4,mxmenu-2
           acmenu(i)=.false.
901      continue
         acmenu(6)=.true.
         call noirci(fmenu(1,6))
         call demkmn(6)
         call afmenu(6)
         calcu=0
         call scrtch('application preparation du maillage')
c         i=analx(action,0)
         return
       elseif(act.eq.999)then
c        action speciale d'appel du niveau superieur si il existe
c         i=analx(action,vlmenu)
         return
       endif
 
       goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20
     +    ,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39
     +    ,40,41,42,43,44,45,46,47,48,49,50,51,52,53,54,55,56,57,58
     +    ,59,60,61,62,63,64,65,66,67,68,69,70,71,72,73),act
       write(buf,'(''APPLI2, ACTION ERRONNEE:='',I6)')act
       call scrtch(buf)
       return
 
1      continue
          call scrtch('On n''a rien compris!')                          #FR
C         call scrtch('We do not understand!')                          #GB
         call menumk(numn,mkcas1,unmark)
         call menumk(numn,mkcas2,unmark)
         call menumk(numn,mkcas3,unmark)
         return
 
2      continue
c         print*,act,': init'
         pstack=0
c        axe = oy
         ax(0)=droite
         ax(1)=1.
         ax(2)=0.
         ax(3)=0.
         return
 
3      continue
c         print*,act,': push'
         pstack=pstack+1
         if(pstack.gt.4)then
           call scrtch('APPLI2:ERREUR DANS PUSH:OVERFLOW')
           pstack=0
           return
         endif
         padr(pstack)=adr
         if(adr.eq.nul)return
c        on empile l'element
         do 301 i=0,5
           stack(i,pstack)=bd(i,adr)
301      continue
         return
 
4      continue
c         print*,act,': push_coord  , adresse du support:',adr
         pstack=pstack+1
         if(pstack.gt.4)then
           call scrtch('APPLI2:ERREUR DANS PUSH:OVERFLOW')
           pstack=0
           return
         endif
         padr(pstack)   =adr
         adr=nul
         stack(0,pstack)=point
         stack(1,pstack)=x
         stack(2,pstack)=y
         call ligh3(-1,-1,coloro)
         call draw(stack(0,pstack))
         return
 
5      continue
c         print*,act,': nuref',numer
         nureff=numer
         call afetat
         return
 
6      continue
c         print*,act,': generer'
         if(verift())then
           call gener2(label)
         else
          call scrtch('APPLI2:ERREUR DANS LA VERIFICATION DES DOMAINES')
         endif
         return
 
7      continue
c         print*,act,': raison',numer
         raisoo=abs(numer)
         call afetat
         return
 
8      continue
c         print*,act,': nbnode',numer
         nbintr=min(max(abs(int(numer)),1),mxnode)
         call afetat
         return
 
9      continue
c         print*,act,': ref_ligne'
c        affecte un numero de ref a la ligne (a chaque partie de la lign
c        en stack(1) on a (a ou s), en stack(2) on a point ou coord
c        la ligne doit appartenir a une meme composante (ptcomp)
         link=ligne(padr(1),ptcomp,padr(2))
c        affecte nureff aux elements de link
         i=mapc(refelm,link)
         return
 
10     continue
c         print*,act,': ref_noeuds_ligne'
c        affecte un numero de ref aux noeuds de la ligne
c         (extremitees de chaque partie)
c        en stack(1) on a (a ou s), en stack(2) on a point ou coord
c        la ligne doit appartenir a une meme composante (ptcomp)
         link=ligne(padr(1),ptcomp,padr(2))
c        affecte nureff aux extremitees des elements de link
         i=mapc(refext,link)
         return
 
11     continue
c         print*,act,': ref_noeuds_point',padr(1)
c        affecte un numero de ref a un point ou a une extremitee
c        en stack(0,1) on a  p a s spl ou coord
         if(padr(1).eq.nul)then
            call scrtch(
     +       'On ne peut changer la ref d''un point immediat')          #FR
C    +       'It is impossible to change the ref of '                   #GB
C    +               //' immediate points')                             #GB
          return
         endif
         i=padr(1)
         call drawad(i,-1)
         if(vlmenu.eq.coord)then
c          recherche de quelle extremitee il sagit
           if(nextrm.eq.1)then
c             print*,'extremite 1'
             if(fissur(i))then
               if(sens(i).eq.gauche)then
                 nuref1(gauche,i)=nureff
               else
                 nuref1(droit,i)=nureff
               endif
             else
               nuref1(gauche,i)=nureff
               nuref1(droit,i)=nureff
             endif
c            coherence a l'extremite 1
             call coherx(i,1)
           elseif(nextrm.eq.2)then
c             print*,'extremite 2'
             if(fissur(i))then
               if(sens(i).eq.gauche)then
                 nuref2(gauche,i)=nureff
               else
                 nuref2(droit,i)=nureff
               endif
             else
               nuref2(gauche,i)=nureff
               nuref2(droit,i)=nureff
             endif
c            coherence a l'extremite 2
             call coherx(i,2)
           else
             call scrtch('ON NE PEUT REFERENCER UN POINT IMMEDIAT')
           endif
         else
c          numero de ref au point
           nuref(gauche,i)=nureff
           nuref(droit,i)=nureff
         endif
         call drawad(i,0)
         return
 
12     continue
c         print*,act,': nbnode_ligne'
c        repartie le nombre d'intervals sur les differentes
c        parties de la ligne
c        en stack(1) on a (a ou s), en stack(2) on a point ou coord
         call freel(link)
         link=ligne( padr(1) , ptcomp , padr(2) )
         call aligne(link)
         call nodlig(link,nbintr)
         call freel(link)
         return
 
13     continue
c         print*,act,': extremitee2:'
c         calcul la deuxieme extremitee de l'element au niveau 2 de pile
c         et met cette extremitee au niveau 2 de pile
         if(padr(2).eq.nul)then
           call scrtch('On ne peut calculer les extremitees'
     +              // ' d''un point immediat')
           return
         endif
         call extrm2(padr(2),xx1,yy1,xx2,yy2)
         if((x-xx2)**2+(y-yy2)**2.lt.(x-xx1)**2+(y-yy1)**2)then
           stack(1,2)=xx2
           stack(2,2)=yy2
         else
           stack(1,2)=xx1
           stack(2,2)=yy1
         endif
         stack(0,2)=point
         vlmenu=coord
         adr=nul
         return
 
14     continue
c         print*,act,': ligne_interieur '
         link=ligne(padr(1),ptcomp,padr(2))
         call aligne(link)
         cdr(car(car(ptdomn)))=appenx(cdr(car(car(ptdomn))),link)
         i=mapc(facbd,link)
         i=mapc(drawbd,link)
         return
 
15     continue
c        voir tout domaines
         call lookdo
         return
 
16     continue
c         print*,act,':composante_exterieur=',ptcomp,' du domaine',ptdom
c        action venant apres une designation de domaine
         if(ptcomp.eq.nil)then
           call scrtch('L''ELEMENT DESIGNE N''EST PAS UNE COMPOSANTE')
         elseif(ptdomn.eq.nil)then
           call addomn(ptdomn)
           cdr(car(ptdomn))=cons(ptcomp,nil)
           car(car(car(car(ptdomn))))=nudsd
         endif
         return
 
17     continue
c         print*,act,': add_composante',ptcomp,' au domaine',ptdomn
         if(ptdomn.ne.nil)then
c           print*,'on complete le domaine',ptdomn,' par la composante'
c     +           ,ptcomp
c          on l'insert apres la premiere composante (exterieure) en tete
c           des trous (si il y en une)
           cdr(car(ptdomn))=appenx(cdr(car(ptdomn)),cons(ptcomp,nil))
         endif
         return
 
18     continue
c         print*,act,': voir_composante',ptcomp
c         (ptcomp retourne par pick)
         call voirco(ptcomp)
         return
 
19     continue
c         print*,act,': pick_composante dont on a designe l''element'
c     +         ,padr(pstack)
c           ( a | s | spl) en stack(pstack) renvoie ptcomp pointant sur
c         une cellule  dont le car et le cdr pointent
c         sur les composantes auquelles l'element appartient
         pt2=pkcomp(padr(pstack))
c         on prend toujours le car, c'est a dire celui du cote >0 (gauch
c         de l'element designe
         ptcomp=car(pt2)
         return
 
20     continue
c        mark1
         if(numenu.eq.numn)then
           call menumk(numn,mkcas1,unmark)
           call menumk(numn,mkcas2,unmark)
           call menumk(numn,mkcas3,unmark)
           mkcas1=nucase
           call menumk(numn,mkcas1,vmark)
         endif
         return
 
21     continue
c         print*,'raison_ligne: pstack=',pstack
c        affecte la raison a la ligne
c        en stack(1) on a (a ou s), en stack(2) on a point ou coord
         link=ligne(padr(1),ptcomp,padr(2))
c        affecte la raison raisoo aux elements de la liste link
         i=mapc(reselm,link)
         call freel(link)
         return
 
22     continue
c         print*,act,': raison_compo',ptcomp
c        affecte une raison  a touts les elements de la composante ptcom
         link=ligne(car(car(ptcomp)),ptcomp,car(car(ptcomp)))
c        affecte la raison raisoo aux elements de la liste link
         i=mapc(reselm,link)
         call freel(link)
         return
 
23     continue
c         print*,act,': raison_elm',padr(1)
c        affecte la raison raisoo a padr(1)
         call reselm(padr(1))
         return
 
24     continue
c         print*,act,': voir_domaine',ptdomn
         if(verifd(ptdomn))then
           call voirdo(ptdomn)
         endif
         return
 
25     continue
c         print*,act,': pick_domaine, dont on a designer la composante'
c     +         ,ptcomp
c            ( a | s | p) en stack(pstack) renvoie ptdomn pointant sur
c            le domaine auquel appartient l'element
c            on a toujours appeler pick_composante avant, donc ptcomp es
         ptdomn=pkdomn(ptcomp,padr(pstack))
         return
 
26     continue
c         print*,act,': retirer_domaine',ptdomn
         call dtdomn(ptdomn)
         return
 
27     continue
c         print*,act,': verif_domaine',ptdomn
         bool=verifd(ptdomn)
         return
 
28     continue
c         print*,act,': raz_domns'
2801     continue
         ptdomn=sdomn
         if(ptdomn.ne.nil)then
           call dtdomn(ptdomn)
           goto 2801
         endif
         return
 
29     continue
c        mark2
         if(numenu.eq.numn)then
           call menumk(numn,mkcas2,unmark)
           call menumk(numn,mkcas3,unmark)
           mkcas2=nucase
           call menumk(numn,mkcas2,vmark)
         endif
         return
 
30     continue
c         print*,act,': retirer_element_interieur',padr(pstack)
c     +             ,' au domaine', ptdomn
         if(ptdomn.ne.nil)then
           cdr(car(car(ptdomn)))=
     +                        removx(padr(pstack),cdr(car(car(ptdomn))))
         endif
         return
 
31     continue
c         print*,act,': element_interieur',padr(pstack)
         if(ptdomn.ne.nil)then
          cdr(car(car(ptdomn)))=cons(padr(pstack),cdr(car(car(ptdomn))))
          call drawad(padr(pstack),-1)
          call drawad(padr(pstack),0)
         endif
         return
 
32     continue
c         print*,act,': numero_domaine',nureff
         nudsd=nureff
c        affecte un numero de sous domaine au domaine ptdomn
         if(ptcomp.eq.nil)then
           call scrtch('L''ELEMENT DESIGNE N''EST PAS UNE COMPOSANTE')
         elseif(ptdomn.eq.nil)then
           call addomn(ptdomn)
           cdr(car(ptdomn))=cons(ptcomp,nil)
           car(car(car(car(ptdomn))))=nudsd
         endif
         car(car(car(car(ptdomn))))=nudsd
         if(verifd(ptdomn))then
           call voirdo(ptdomn)
         endif
         return
 
33     continue
c        axe passant par les 2 points en pile
         call drp1p2(ax,stack(0,1),stack(0,2))
         call thick(epais)
         call draw3(0)
         call ligh3(-1,-1,coloro)
         call draw(ax)
         return
 
34     continue
c         print*,act,': nbnode_elm',padr(1)
c        affect le nombre d'intervals nbintr a l'element padr(1)
         compt1=nbintr+1
         call nodelm(padr(1),compt1)
         return
 
35     continue
c         print*,act,': nbnode_compo',ptcomp
c        affecte  nbintr intervals a la composante ptcomp
         call freel(link)
         link=ligne(car(car(ptcomp)),ptcomp,car(car(ptcomp)))
         call aligne(link)
         call nodlig(link,nbintr)
         call freel(link)
         return
 
36     continue
c         print*,act,': ref_noeuds_compo',ptcomp
c        affecte un numero de reference a touts les noeuds
c              de la composante ptcomp
c        ptcomp pointe sur la composante.
         link=ligne(car(car(ptcomp)),ptcomp,car(car(ptcomp)))
c        affecte nureff aux extremitees des elements de link
         i=mapc(refext,link)
         return
 
37     continue
c         print*,act,': ref_noeuds_domn',ptdomn
c        affecte un numero de reference a touts les noeuds
c              du domaine ptdomn
         if(numenu.eq.numn)then
           call menumk(numn,mkcas2,unmark)
         endif
c        traitement des composantes du domaine
         if(ptcomp.eq.nil)then
           call scrtch('L''ELEMENT DESIGNE N''EST PAS UNE COMPOSANTE')
         elseif(ptdomn.eq.nil)then
           call addomn(ptdomn)
           cdr(car(ptdomn))=cons(ptcomp,nil)
           car(car(car(car(ptdomn))))=nudsd
         endif
         pt2=cdar(ptdomn)
3700     continue
         if(pt2.ne.nil)then
           link=ligne(car(car(car(pt2))),car(pt2),car(car(car(pt2))))
c          affecte nureff aux extremitees des elements de link
           i=mapc(refext,link)
           call freel(link)
c          composante suivante
           pt2=cdr(pt2)
           goto 3700
         endif
c        traitement des elements interieurs du domaine
c        affecte nureff aux extremitees des elements interieurs
         i=mapc(refext,cdr(car(car(ptdomn))))
         return
 
38     continue
c         print*,act,': ref_ligne_compo',ptcomp
c        affecte un numero de ref a chaque element de la composante ptco
c        ptcomp pointe sur la composante.
         link=ligne(car(car(ptcomp)),ptcomp,car(car(ptcomp)))
c        affecte nureff aux elements de link
         i=mapc(refelm,link)
         call freel(link)
         return
 
39     continue
c         print*,act,': ref_ligne_domn',ptdomn
c        affecte un numero de ref a chaque element du domaine ptdomn
         if(numenu.eq.numn)then
           call menumk(numn,mkcas2,unmark)
         endif
c        traitement des composantes du domaine
         if(ptcomp.eq.nil)then
           call scrtch('L''ELEMENT DESIGNE N''EST PAS UNE COMPOSANTE')
         elseif(ptdomn.eq.nil)then
           call addomn(ptdomn)
           cdr(car(ptdomn))=cons(ptcomp,nil)
           car(car(car(car(ptdomn))))=nudsd
         endif
         pt2=cdar(ptdomn)
3900     continue
         if(pt2.ne.nil)then
           link=ligne(car(car(car(pt2))),car(pt2),car(car(car(pt2))))
c          affecte nureff aux elements de link
           i=mapc(refelm,link)
           call freel(link)
c          composante suivante
           pt2=cdr(pt2)
           goto 3900
         endif
c        traitement des elements interieurs du domaine
c        affecte nureff aux elements interieurs
         i=mapc(refelm,cdr(car(car(ptdomn))))
         return
 
40     continue
c       print*,act,': ref_noeuds_elm',padr(1)
c      affecte un numero de ref aux 2 extremitees de l'element padr(1)
       if(sens(padr(1)).eq.gauche)then
         call refext(padr(1))
       else
         call refext(-padr(1))
       endif
       return
 
41     continue
c       print*,act,': ref_ligne_elm',padr(1)
c      affecte un numero de ref a l'element padr(1)
       if(sens(padr(1)).eq.gauche)then
         call refelm(padr(1))
       else
         call refelm(-padr(1))
       endif
       return
 
42     continue
c       print*,'gen_base  generation d''une base pour vision'
c              (permet de faire des objets de rotation ou des prismes)
       call genbas(label,ax,ptcomp)
       return
 
43     continue
c       print*,act,': retirer_comp',ptcomp,' au domaine',ptdomn
       if(ptdomn.eq.nil)then
         call scrtch('DOMAINE NON DETERMINE')
         return
       endif
       call dtcodo(ptdomn,ptcomp)
       return
 
44     continue
c      triangle domaine en triangles
         if(ptcomp.eq.nil)then
           call scrtch('L''ELEMENT DESIGNE N''EST PAS UNE COMPOSANTE')
         elseif(ptdomn.eq.nil)then
           call addomn(ptdomn)
           cdr(car(ptdomn))=cons(ptcomp,nil)
           car(car(car(car(ptdomn))))=nudsd
         endif
       pt=cdaaar(ptdomn)
       car(pt)=triang
       return
 
45     continue
c      ligne_premier_cote domaine en quadrangles pures
         if(ptcomp.eq.nil)then
           call scrtch('L''ELEMENT DESIGNE N''EST PAS UNE COMPOSANTE')
         elseif(ptdomn.eq.nil)then
           call addomn(ptdomn)
           cdr(car(ptdomn))=cons(ptcomp,nil)
           car(car(car(car(ptdomn))))=nudsd
         endif
       pt=cdaaar(ptdomn)
       car(pt)=quadra
       call freel(link)
       ptcomp=cadar(ptdomn)
       link=ligne(padr(1),ptcomp,padr(2))
c      affichage de la premiere ligne
       i=mapc(facbd,link)
       i=mapc(drawbd,link)
c      on sauve l'adresse des elements de debut et de fin du premier cot
       car(cdr(pt))=car(link)
       car(cdr(cdr(pt)))=car(last(link))
 
4599   continue
c      on force la composante exterieure a avoir son premier element
c      identique au premier element pour quadrangle (ceci pour la genera
c      adresse debut de la composante
       pttbd =caar(ptcomp)
c      debut de la composante a droite ou a gauche
       nuextr=cdar(ptcomp)
c      adresse 1ere ligne du quadrangle
       adres2=cadr(pt)
c      on suit les chainages conx a partir de pttbd
c      jusqu"a ce que l'on retrouve adres2
4500   continue
       pt1=conx(nuextr,pttbd)
       nuextr=cnx(nuextr,pttbd)
       pttbd=pt1
       if(pttbd.eq.adres2)then
         cdr(car(ptcomp))=nuextr
         car(car(ptcomp))=cadr(pt)
       else
         goto 4500
       endif
       return
 
46     continue
c      regulier  quadrangles en triangles reguliers ou pas
         if(ptcomp.eq.nil)then
           call scrtch('L''ELEMENT DESIGNE N''EST PAS UNE COMPOSANTE')
         elseif(ptdomn.eq.nil)then
           call addomn(ptdomn)
           cdr(car(ptdomn))=cons(ptcomp,nil)
           car(car(car(car(ptdomn))))=nudsd
         endif
       pt=cdaaar(ptdomn)
       car(pt)=quatri
       car(cddddr(pt))=min(max(int(numer),non),droit)
       goto 4599
 
47     continue
c      coins    quadrangles  en triangles coins traites ou pas
         if(ptcomp.eq.nil)then
           call scrtch('L''ELEMENT DESIGNE N''EST PAS UNE COMPOSANTE')
         elseif(ptdomn.eq.nil)then
           call addomn(ptdomn)
           cdr(car(ptdomn))=cons(ptcomp,nil)
           car(caaar(ptdomn))=nudsd
         endif
       pt=cdaaar(ptdomn)
       car(pt)=quatri
       if(numer.ne.oui)then
         numer=non
       endif
       car(cdddr(pt))=numer
       goto 4599
 
48     continue
c      elm_premier_cote domaine en quadrangles pures
         if(ptcomp.eq.nil)then
           call scrtch('L''ELEMENT DESIGNE N''EST PAS UNE COMPOSANTE')
         elseif(ptdomn.eq.nil)then
           call addomn(ptdomn)
           cdr(car(ptdomn))=cons(ptcomp,nil)
           car(caaar(ptdomn))=nudsd
         endif
       pt=cdaaar(ptdomn)
       car(pt)=quadra
       ptcomp=cadar(ptdomn)
c      affichage du premier cote
       call drawad(padr(1),-1)
       call drawad(padr(1),1)
c      on sauve l'adresse des elements de debut et de fin du premier cot
       car(cdr(pt))=padr(1)
       car(cddr(pt))=padr(1)
       goto 4599
 
49     continue
c      quatre_cotes ( on a en pile les 4 sommets du quadrangle)
c        en stack(0,1) on a :  p, a, s, spl, coord
       count=0
4955   continue
       if(ptcomp.eq.nil)then
         call scrtch('L''ELEMENT DESIGNE N''EST PAS UNE COMPOSANTE')
       elseif(ptdomn.eq.nil)then
         call addomn(ptdomn)
         cdr(car(ptdomn))=cons(ptcomp,nil)
         car(caaar(ptdomn))=nudsd
       endif
c      link de tout les elements de la composante
       call freel(link)
       link=ligne(car(car(ptcomp)),ptcomp,car(car(ptcomp)))
       call aligne(link)
c      nombre de points sur la composante
       comptc=0
       pt1=link
4911   continue
       if(pt1.ne.nil)then
         comptc=comptc+nbnode(car(pt1))-1
         pt1=cdr(pt1)
         goto 4911
       endif
c      recherche de padr(i) (i=1...4) de son suivant et de son predecess
       do 4998 i=1,4
         next(i)=nil
         pt1=link
         preced(i)=car(last(link))
4999     continue
         j=j+1
         if(pt1.ne.nil)then
           if(car(pt1).eq.padr(i))then
             if(cdr(pt1).eq.nil)then
               next(i)=car(link)
             else
               next(i)=cadr(pt1)
             endif
           else
             preced(i)=car(pt1)
             pt1=cdr(pt1)
             goto 4999
           endif
         endif
         if(next(i).eq.nil)then
           call scrtch('ERREUR GRAVE, ON NE RETROUVE PAS LES ELEMENTS'
     +            //   ' DESIGNES')
           return
         endif
4998   continue
 
       padr(5)=padr(1)
       stack(1,5)=stack(1,1)
       stack(2,5)=stack(2,1)
       next(5)=next(1)
       preced(5)=preced(1)
       do 4997 i=1,4
c        creation des premiers et derniers elements des cotes
c        extremitees du suivant de i
         if(next(i).eq.nil)then
           call scrtch('Aucun des 4 sommets ne doivent etre des points'
     +             //  ' immediats')
           return
         endif
         call extrm2(next(i),xx1,yy1,xx2,yy2)
         dd1=sqrt((stack(1,i)-xx1)**2+(stack(2,i)-yy1)**2)
         dd2=sqrt((stack(1,i)-xx2)**2+(stack(2,i)-yy2)**2)
         if(dd1.le.eps.or.dd2.le.eps)then
           prem(i)=next(i)
         else
           prem(i)=padr(i)
         endif
c        extremitees du suivant de i+1
         call extrm2(next(i+1),xx1,yy1,xx2,yy2)
         dd1=sqrt((stack(1,i+1)-xx1)**2+(stack(2,i+1)-yy1)**2)
         dd2=sqrt((stack(1,i+1)-xx2)**2+(stack(2,i+1)-yy2)**2)
         if(dd1.le.eps.or.dd2.le.eps)then
           der(i)=padr(i+1)
         else
           der(i)=preced(i+1)
         endif
         linki(i)=nil
         if(prem(i).eq.der(i))then
           linki(i)=cons(prem(i),nil)
         else
           linki(i)=ligne(prem(i),ptcomp,der(i))
           call aligne(linki(i))
         endif
4997   continue
 
c      nombre d'intervals sur le premier cote
       compt1=0
       pt1=linki(1)
4901   continue
       if(pt1.ne.nil)then
         compt1=compt1+nbnode(car(pt1))-1
         pt1=cdr(pt1)
         goto 4901
       endif
 
c      nombre d'intervals sur le deuxieme cote
       compt2=0
       pt1=linki(2)
4902   continue
       if(pt1.ne.nil)then
         compt2=compt2+nbnode(car(pt1))-1
         pt1=cdr(pt1)
         goto 4902
       endif
 
       if(comptc-2*compt1.lt.0)then
         write(buf,4912)
4912     format(1x,'ATTENTION: LE NOMBRE DE POINTS DU SOUS DOMAINE'
     +       ,' EST BIZAREMENT REPARTI, ON INTERVERTI LES DESIGNATIONS')
         call scrtch(buf)
         print*,'APPLI2 49:NOMBRE DE POINTS SUR LA COMPOSANTE,',comptc
     +            ,' SUR 1ER COTE,',compt1
         count=count+1
         if(count.le.1)then
c          on interverti 2 et 4
           i=padr(2)
           padr(2)=padr(4)
           padr(4)=i
           do 4956 i=0,5
             xx1=stack(i,2)
             stack(i,2)=stack(i,4)
             stack(i,4)=xx1
4956       continue
           goto 4955
          else
            call scrtch('ON ABANDONNE, REDESIGNEZ CE QUADRANGLE!')
            return
          endif
       endif
 
c      affectation du bon nombre d'intervals au 3ieme cote
       call nodlig(nrever(linki(3)),compt1)
c      affectation du bon nombre d'intervals au 4ieme cote
       call nodlig(nrever(linki(4)),compt2)
 
       pt=cdaaar(ptdomn)
       car(pt)=quadra
       ptcomp=cadar(ptdomn)
c      affichage de la premiere ligne
       i=mapc(facbd,linki(1))
       i=mapc(drawbd,linki(1))
c      on sauve l'adresse des elements de debut et de fin du premier cot
       car(cdr(pt))=car(linki(1))
       car(cdr(cdr(pt)))=car(last(linki(1)))
       call freel(linki(1))
       call freel(linki(2))
       call freel(linki(3))
       call freel(linki(4))
       goto 4599
 
50     continue
c        umark1
         if(numenu.eq.numn)then
           call menumk(numn,mkcas1,unmark)
           call menumk(numn,mkcas2,unmark)
           call menumk(numn,mkcas3,unmark)
         endif
         return
 
51     continue
c        umark2
         if(numenu.eq.numn)then
           call menumk(numn,mkcas2,unmark)
           call menumk(numn,mkcas3,unmark)
         endif
         return
 
52     continue
c        lg_interval  recupere la longueur d'un interval ==> lgintr
         lgintr=max(abs(numer),eps)
         call afetat
         return
 
53     continue
c        lg_ligne   calcule le nombre de noeuds de chaque element
c                   en fonction de lgintr et de la longueur de la ligne
c        en stack(1) on a (a ou s), en stack(2) on a point ou coord
         call freel(link)
         link=ligne( padr(1) , ptcomp , padr(2) )
         call aligne(link)
         pt=link
5300     continue
         if(pt.ne.nil)then
           nbn=int(lngelm(car(pt))/lgintr)+1
           call nodelm(car(pt),nbn)
           pt=cdr(pt)
           goto 5300
         endif
         call freel(link)
         return
 
54     continue
c        lg_compo   calcule le nombre de noeuds de chaque element
c                   en fonction de lgintr et de la longueur de la compos
         call freel(link)
         link=ligne(car(car(ptcomp)),ptcomp,car(car(ptcomp)))
         call aligne(link)
         pt=link
5400     continue
         if(pt.ne.nil)then
           nbn=int(lngelm(car(pt))/lgintr)+1
           call nodelm(car(pt),nbn)
           pt=cdr(pt)
           goto 5400
         endif
         call freel(link)
         return
 
55     continue
c        lg_elem   calcule le nombre de noeuds de l'element
c                  en fonction de lgintr et de la longueur de l'element
         nbn=int(lngelm(padr(1))/lgintr)+1
         call nodelm(padr(1),nbn)
         return
 
56     continue
c        mark3
         if(numenu.eq.numn)then
           call menumk(numn,mkcas3,unmark)
           mkcas3=nucase
           call menumk(numn,mkcas3,vmark)
         endif
         return
 
57     continue
c        umark3
         if(numenu.eq.numn)then
           call menumk(numn,mkcas3,unmark)
         endif
         return
 
58     continue
c        de_fissure_tout
         do 5800 i=1,ptbd
           if(    bd(0,i).eq.arc
     +        .or.bd(0,i).eq.segmen
     +        .or.bd(0,i).eq.spline)then
             if(fissur(i))then
               call unfiss(i)
             endif
           endif
5800     continue
         return
 
59     continue
c        de_fissure_ligne
         link=ligne(padr(1),ptcomp,padr(2))
         i=mapc(unfiss,link)
         return
 
60     continue
c        de_fissure_compo
         link=ligne(car(car(ptcomp)),ptcomp,car(car(ptcomp)))
         i=mapc(unfiss,link)
         return
 
61     continue
c        de_fissure_elm
         call unfiss(padr(1))
         return
 
62     continue
c        fissure_ligne
         link=ligne(padr(1),ptcomp,padr(2))
         i=mapc(dofiss,link)
         return
 
63     continue
c        fissure_compo
         link=ligne(car(car(ptcomp)),ptcomp,car(car(ptcomp)))
         i=mapc(dofiss,link)
         return
 
64     continue
c        fissure_elm
         call dofiss(padr(1))
         return
 
65     continue
c        fissure_tout
         do 6500 i=1,ptbd
           if(    bd(0,i).eq.arc
     +        .or.bd(0,i).eq.segmen
     +        .or.bd(0,i).eq.spline)then
             call dofiss(i)
           endif
6500     continue
         return
 
66     continue
c        nbnode_tout
         do 6600 i=1,ptbd
           if(    bd(0,i).eq.arc
     +        .or.bd(0,i).eq.segmen
     +        .or.bd(0,i).eq.spline)then
             compt1=nbintr+1
             call nodelm(i,compt1)
           endif
6600     continue
         return
 
67     continue
c        raison_tout
         do 6700 i=1,ptbd
           if(    bd(0,i).eq.arc
     +        .or.bd(0,i).eq.segmen
     +        .or.bd(0,i).eq.spline)then
             call reselm(i)
           endif
6700     continue
         return
 
68     continue
c        ref_noeuds_tout
         do 6800 i=1,ptbd
           call refext(i)
           if(fissur(i))then
             call refext(-i)
           endif
6800     continue
         return
 
69     continue
c        ref_ligne_tout
         do 6900 i=1,ptbd
           if(    bd(0,i).eq.arc
     +        .or.bd(0,i).eq.segmen
     +        .or.bd(0,i).eq.spline)then
             call refelm(i)
             if(fissur(i))then
               call refelm(-i)
             endif
           endif
6900     continue
         return
 
70     continue
c        lg_interval_tout
         do 7000 i=1,ptbd
           if(    bd(0,i).eq.arc
     +        .or.bd(0,i).eq.segmen
     +        .or.bd(0,i).eq.spline)then
             nbn=int(lngelm(i)/lgintr)+1
             call nodelm(i,nbn)
           endif
7000     continue
         return
          
71     continue
c        verif_tous_domaines
         ptdomn=sdomn
7100     continue
         if(ptdomn.ne.nil)then
           bool= verifd(ptdomn)
           ptdomn=cdr(ptdomn)
           goto 7100
         endif
         return

72     continue
c        numero_tous_domaines
         nudsd=nureff
         ptdomn=sdomn
7200     continue
         if(ptdomn.ne.nil)then
c          affecte un numero de sous domaine au domaine ptdomn
           car(car(car(car(ptdomn))))=nudsd
           if(verifd(ptdomn))then
             call voirdo(ptdomn)
           endif
           ptdomn=cdr(ptdomn)
           goto 7200
         endif
         return
 73    continue
c      quatre_cotes_BANDE ( on a en pile les 4 sommets du quadrangle)
c        en stack(0,1) on a :  p, a, s, spl, coord
       count=0
7355   continue
       if(ptcomp.eq.nil)then
         call scrtch('L''ELEMENT DESIGNE N''EST PAS UNE COMPOSANTE')
       elseif(ptdomn.eq.nil)then
         call addomn(ptdomn)
         cdr(car(ptdomn))=cons(ptcomp,nil)
         car(caaar(ptdomn))=nudsd
       endif
c      link de tout les elements de la composante
       call freel(link)
       link=ligne(car(car(ptcomp)),ptcomp,car(car(ptcomp)))
       call aligne(link)
       comptc = nbintlk(-link)
c      nombre de points sur la composante

c      recherche de padr(i) (i=1...4) de son suivant et de son predecess
       do 7398 i=1,4
         next(i)=nil
         pt1=link
         preced(i)=car(last(link))
7399     continue
         j=j+1
         if(pt1.ne.nil)then
           if(car(pt1).eq.padr(i))then
             if(cdr(pt1).eq.nil)then
               next(i)=car(link)
             else
               next(i)=cadr(pt1)
             endif
           else
             preced(i)=car(pt1)
             pt1=cdr(pt1)
             goto 7399
           endif
         endif
         if(next(i).eq.nil)then
           call scrtch('ERREUR GRAVE, ON NE RETROUVE PAS LES ELEMENTS'
     +            //   ' DESIGNES')
           return
         endif
7398   continue
 
       padr(5)=padr(1)
       stack(1,5)=stack(1,1)
       stack(2,5)=stack(2,1)
       next(5)=next(1)
       preced(5)=preced(1)
       do 7397 i=1,4
c        creation des premiers et derniers elements des cotes
c        extremitees du suivant de i
         if(next(i).eq.nil)then
           call scrtch('Aucun des 4 sommets ne doivent etre des points'
     +             //  ' immediats')
           return
         endif
         call extrm2(next(i),xx1,yy1,xx2,yy2)
         dd1=sqrt((stack(1,i)-xx1)**2+(stack(2,i)-yy1)**2)
         dd2=sqrt((stack(1,i)-xx2)**2+(stack(2,i)-yy2)**2)
         if(dd1.le.eps.or.dd2.le.eps)then
           prem(i)=next(i)
         else
           prem(i)=padr(i)
         endif
c        extremitees du suivant de i+1
         call extrm2(next(i+1),xx1,yy1,xx2,yy2)
         dd1=sqrt((stack(1,i+1)-xx1)**2+(stack(2,i+1)-yy1)**2)
         dd2=sqrt((stack(1,i+1)-xx2)**2+(stack(2,i+1)-yy2)**2)
         if(dd1.le.eps.or.dd2.le.eps)then
           der(i)=padr(i+1)
         else
           der(i)=preced(i+1)
         endif
         linki(i)=nil
         if(prem(i).eq.der(i))then
           linki(i)=cons(prem(i),nil)
         else
           linki(i)=ligne(prem(i),ptcomp,der(i))
           call aligne(linki(i))           
         endif
7397   continue
       compt1 = nbintlk(-linki(1))
       compt2 = nbintlk(-linki(2))
       compt3 = nbintlk(-linki(3))
       compt4 = nbintlk(-linki(4))
       print *,'+', compt1,compt2,compt3,compt4,' = ', comptc
       if(comptc.ne.compt1+compt2+compt3+compt4) then 
        write(buf,7312)
7312     format(1x,'ATTENTION: LE NOMBRE DE POINTS DU SOUS DOMAINE'
     +       ,' EST BIZAREMENT REPARTI, ON INTERVERTI LES DESIGNATIONS')

         call scrtch(buf)
         print*,'APPLI2 73::NOMBRE DE POINTS SUR Les cote 2 & 4:',
     +          compt2,compt4 ,
     +          ' ou cote 1 & 3 =',compt1,compt3 
        count=count+1
         if(count.le.1)then
c          on interverti 2 et 4
           i=padr(2)
           padr(2)=padr(4)
           padr(4)=i
           do 7356 i=0,5
             xx1=stack(i,2)
             stack(i,2)=stack(i,4)
             stack(i,4)=xx1
7356       continue
           goto 7355
          else
            call scrtch('ON ABANDONNE, REDESIGNEZ CE QUADRANGLE!')
            call freel(linki(1))
            call freel(linki(2))
            call freel(linki(3))
            call freel(linki(4))
            return
          endif
       endif
       
       print *, compt1,compt2,compt3,compt4
       do i =1, 4
        print *,' link ',i,linki(i),last(linki(i))
        print *,'   car(', car(linki(i)),car(last(linki(i)))
       enddo
       pt=cdaaar(ptdomn)
       car(pt)=bande
       ptcomp=cadar(ptdomn)
c      affichage de la premiere ligne
       i=mapc(facbd,linki(1))
       i=mapc(drawbd,linki(1))
       if(compt2.eq.compt4) then
        i=mapc(facbd,linki(1))
        i=mapc(drawbd,linki(1))
        car(cdr(pt))                =car(linki(1))
        car(cdr(cdr(pt)))           =car(last(linki(1)))
        car(cdr(cdr(cdr(pt))))      =car(linki(2))
        car(cdr(cdr(cdr(cdr(pt))))) =car(last(linki(2)))
       else
        i=mapc(facbd,linki(2))
        i=mapc(drawbd,linki(2))
        car(cdr(pt))                =car(linki(2))
        car(cdr(cdr(pt)))           =car(last(linki(2)))
        car(cdr(cdr(cdr(pt))))      =car(linki(3))
        car(cdr(cdr(cdr(cdr(pt))))) =car(last(linki(3)))
       endif
       call freel(linki(1))
       call freel(linki(2))
       call freel(linki(3))
       call freel(linki(4))

c      on force la composante exterieure a avoir son premier element
c      identique au premier element pour quadrangle (ceci pour la genera
c      adresse debut de la composante
       pttbd =caar(ptcomp)
c      debut de la composante a droite ou a gauche
       nuextr=cdar(ptcomp)
c      adresse 1ere ligne du quadrangle
       adres2=cadr(pt)
c      on suit les chainages conx a partir de pttbd
c      jusqu"a ce que l'on retrouve adres2

7300   continue
       pt1=conx(nuextr,pttbd)
       nuextr=cnx(nuextr,pttbd)
       pttbd=pt1
       if(pttbd.eq.adres2)then
         cdr(car(ptcomp))=nuextr
         car(car(ptcomp))=cadr(pt)
       else
         goto 7300
       endif
       return
 

       end
