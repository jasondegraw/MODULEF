      integer function cnstr2(act)
      integer act
c
      save
c
c     actions de construction (menu 4) (au dessus)
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c
c      external anal4,monit,lireg4
c      integer anal4,monit,lireg4
c
c       integer pile(64),debutg,sizpil,ppile
c
c      stack = pile des entrees      (pointee par pstack)
c      padr  = pile des adresses des objets pointes (pointee par pstack)
c      desig = pile des designations (pointee par pstack)
c      res = pile des resultats le resultat choisi par ambiguite est
c            pointe par solut
c      solut = numero de la solution la meilleur
c      nbsol = nombre de solutions possibles
c         ....... on a en plus pour ctgccc .......
c      pttg  = pile des trois points de tangence pour chaque solution
c      tnum  = pile des numero des solutions dans un ensemble ( 0...53)
c      typcre = type a creer (vide,point,droite,cercle,segment,arc,splin
       integer typcre
c
       external atang2,dtp1xx,dtp1sp,fndrs,fndra,fndrsp,alloc
       real atang2,dtp1xx,dtp1sp
       integer fndrs,fndra,fndrsp,alloc
c
      external testpx
      logical testpx
      logical drawp
 
       real stack(0:5,6),desig(0:5,3),dist,dist2,ang1,ang2,ang3
     +                  ,res(0:5,16),rais(16)
     +                  ,pm(0:3),pj(0:3),pttg(0:5,3,16),dx,dy
     +                  ,savept(0:5),pw(0:3),xx1,yy1,xx2,yy2
     +                  , rapp
       integer nurf(2,16),nurf1(2,16),nurf2(2,16),nbnd(16),cnstr(3)
 
       integer pstack,solut,libre,i,ii,j,k,nbsol,tnum(8),padr(16),mjx
       integer adrspl,tetspl
 
c----  dcl pour les splines
       integer pt,pt1
c      gen=0 pour couper les splines (itspxx)
       integer gen
       real epsr
c      tableau pour recevoir les points intermediaires
       real xc(0:mxnode),yc(0:mxnode)
c      nom du fichier de lecture des points
       character*32 namept
c      etiquette logique du fichier de lecture des points
       integer nfpt
       logical bool,bool1
c------------------------------------
c      case marquee,numero menu
       integer mkcas1,mkcas2,mkcas3,numn
 
       cnstr2=0
       if(act.eq.0)then
c        action vide
         return
       elseif(act.lt.0)then
c         print*,'initialisation de cnstr2'
         pstack=0
         desig(0,1)=0.
         desig(0,2)=0.
         desig(0,3)=0.
         copies=0
         nombre=0
         typcre=vide
         adrspl=nil
         mkcas1=1
         mkcas2=19
         mkcas3=1
         numn=4
         appli=const
         do 701 i=4,mxmenu-2
           acmenu(i)=.false.
701      continue
         acmenu(4)=.true.
         call noirci(fmenu(1,4))
         call demkmn(4)
         call afmenu(4)
         calcu=0
c        i=analx(action,0)
         return
       elseif(act.eq.999)then
c        action speciale d'appel du niveau superieur si il existe
c         i=analx(action,vlmenu)
         return
       endif
 
       goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20
     +     ,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40
     +     ,41,42,43,44,45,46,47,48,49,50,51,52,53,54,55,56,57,58,59,60
     +     ,61,62,63,64,65,66,67,68,69,70,71,72,73,74,75,76
     +     ),act
       call scrtch('cnstr2:ERREUR systeme: action erronnee.')
       print*,'cnstr2:ERREUR systeme: action erronnee:',act
       return
 
 
1      continue
c      init1
         pstack=1
         return
 
2      continue
c      init
         pstack=0
         return
 
3      continue
c        init2
         pstack=2
         return
 
4      continue
c        push
         pstack=pstack+1
         if(pstack.gt.3)then
           call scrtch('cnstr2:ERREUR dans push:overflow')
           pstack=0
           return
         endif
c        on empile la designation
         desig(1,pstack)=x
         desig(2,pstack)=y
c         print*,'cnstr2:on empile l''element d''adresse',adr,' de type:
c     +         ,bd(0,adr),bd(1,adr),bd(2,adr)
c        on empile la contrainte
         cnstr(pstack)=cnstrn
         padr(pstack)=adr
         if(adr.eq.nul)return
         if(bd(0,adr).eq.arc)then
c          on empile le cercle qui le sous tend
           stack(0,pstack)=sqrt( (bd(1,adr)-bd(3,adr))**2 +
     +                           (bd(2,adr)-bd(4,adr))**2)
           stack(1,pstack)=bd(1,adr)
           stack(2,pstack)=bd(2,adr)
         elseif(bd(0,adr).eq.segmen)then
c          on empile la droite qui le supporte
           stack(0,5)=0.
           stack(1,5)=bd(1,adr)
           stack(2,5)=bd(2,adr)
           stack(0,6)=0.
           stack(1,6)=bd(3,adr)
           stack(2,6)=bd(4,adr)
           call drp1p2(stack(0,pstack),stack(0,5),stack(0,6))
         else
c          on empile l'element
           do 4001 i=0,5
             stack(i,pstack)=bd(i,adr)
4001       continue
         endif
         rais(1)=1.
         nurf(gauche,1)=0
         nurf1(gauche,1)=0
         nurf2(gauche,1)=0
         nurf(droit,1)=0
         nurf1(droit,1)=0
         nurf2(droit,1)=0
         nbnd(1)=2
         rais(2)=1.
         nurf(gauche,2)=0
         nurf1(gauche,2)=0
         nurf2(gauche,2)=0
         nurf(droit,2)=0
         nurf1(droit,2)=0
         nurf2(droit,2)=0
         nbnd(2)=2
         return
 
5      continue
c      push_coord
         pstack=pstack+1
         if(pstack.gt.3)then
           call scrtch('cnstr2:ERREUR dans push_coord:overflow')
           pstack=0
           return
         endif
c        on empile la contrainte
         cnstr(pstack)=cnstrn
c        on empile la designation
         desig(1,pstack)=x
         desig(2,pstack)=y
         padr(pstack)   =adr
         adr=nul
         stack(0,pstack)=0.
         stack(1,pstack)=x
         stack(2,pstack)=y
         call ligh3(-1,-1,coloro)
         call draw(stack(0,pstack))
         rais(1)=1.
         nurf(gauche,1)=0
         nurf1(gauche,1)=0
         nurf2(gauche,1)=0
         nurf(droit,1)=0
         nurf1(droit,1)=0
         nurf2(droit,1)=0
         nbnd(1)=2
         rais(2)=1.
         nurf(gauche,2)=0
         nurf1(gauche,2)=0
         nurf2(gauche,2)=0
         nurf(droit,2)=0
         nurf1(droit,2)=0
         nurf2(droit,2)=0
         nbnd(2)=2
         return
 
6      continue
c      creer (on suppose que l'on avait le resultat dans res(*,solut)
c            et que alloc a trouver une place libre en libre dans la bd)
         if(solut.eq.nul.or.libre.eq.nul)then
           return
         endif
         do 6001 i=0,5
           bd(i,libre)=res(i,solut)
6001     continue
         raison(libre)=rais(solut)
         nuref(gauche,libre)=nurf(gauche,solut)
         nuref1(gauche,libre)=nurf1(gauche,solut)
         nuref2(gauche,libre)=nurf2(gauche,solut)
         nuref(droit,libre)=nurf(gauche,solut)
         nuref1(droit,libre)=nurf1(droit,solut)
         nuref2(droit,libre)=nurf2(droit,solut)
         nbnode(libre)=nbnd(solut)
c        ellimination des degenerescences
         adr=libre
         goto 23
 
7      continue
c      point_immediat
         do 7001 i=0,5
           res(i,1)=stack(i,pstack)
7001     continue
         rais(1)=1.
         nurf(gauche,1)=0
         nurf1(gauche,1)=0
         nurf2(gauche,1)=0
         nurf(droit,1)=0
         nurf1(droit,1)=0
         nurf2(droit,1)=0
         nbnd(1)=2
         nbsol=1
         return
 
8      continue
c        res_egal_bd
         if(adr.eq.nul)then
           goto 7
         endif
         do 8001 i=0,5
           res(i,1)=bd(i,adr)
8001     continue
         rais(1)=raison(adr)
         nurf(gauche,1)=nuref(gauche,adr)
         nurf1(gauche,1)=nuref1(gauche,adr)
         nurf2(gauche,1)=nuref2(gauche,adr)
         nurf(droit,1)=nuref(droit,adr)
         nurf1(droit,1)=nuref1(droit,adr)
         nurf2(droit,1)=nuref2(droit,adr)
         nbnd(1)=nbnode(adr)
         solut=1
         return
 
9      continue
c        alloc
         libre=alloc()
         adr=libre
         return
 
10     continue
c      pjpd
         if(stack(0,1).eq.point)then
c          projection du point stack(*,1) sur droite stack(*,2)
           call pjp1d(res(0,1),stack(0,1),stack(0,2),-distan)
         else
c          projection sur droite stack(*,1) du point stack(*,2)
           call pjp1d(res(0,1),stack(0,2),stack(0,1),-distan)
         endif
         nbsol=1
         return
 
11     continue
c      pjpc
         if(stack(0,1).eq.point)then
c           projection du point stack(*,1) sur le cercle stack(*,2)
         do 11101 i=0,5
            dist=stack(i,1)
            stack(i,1)=stack(i,2)
            stack(i,2)=dist
            dist=desig(i,1)
            desig(i,1)=desig(i,2)
            desig(i,2)=dist
11101    continue
         i=padr(1)
         padr(1)=padr(2)
         padr(2)=i
         endif
c           projection sur cercle stack(*,1) du point stack(*,2)
         call pjp1c1(res,stack(0,2),stack(0,1))
         if((desig(1,1)-res(1,1))**2+(desig(2,1)-res(2,1))**2.gt.
     +      (desig(1,1)-res(1,2))**2+(desig(2,1)-res(2,2))**2)then
           res(1,1)=res(1,2)
           res(2,1)=res(2,2)
         endif
         nbsol=1
         return
 
12     continue
c        itcc   (on ne coupe pas les splines
         gen=1
1200   continue
         if(padr(1).eq.padr(2))then
           nbsol=0
           return
         endif
         if(stack(0,1).eq.spline.or.stack(0,2).eq.spline)then
c          pas plus de 16 points d'intersections
           call itspxx(res(0,1),stack(0,1),stack(0,2),k,padr(1),padr(2)
     +       ,gen)
c          effacement des splines
           if(k.ne.0.and.bd(0,padr(1)).eq.spline.and.gen.eq.0)then
             call drawad(padr(1),-1)
             bd(0,padr(1))=vide
           endif
           if(k.ne.0.and.bd(0,padr(2)).eq.spline.and.gen.eq.0)then
             call drawad(padr(2),-1)
             bd(0,padr(2))=vide
           endif
         else
           call itc1c2(res(0,1),stack(0,1),stack(0,2))
           k=2
         endif
         nbsol=0
c         k=nombre maxi de points d'intersections
         do 12020 i=1,k
          if(res(0,1).eq.point) then
            nbsol=nbsol+1
            do 12010 j=0,5
             res(j,nbsol)=res(j,i)
             pttg(j,1,nbsol)=res(j,i)
             pttg(j,2,nbsol)=res(j,i)
12010       continue
          endif
12020    continue
         return
 
13     continue
c      crcnt centre en pstack  + rayon
         res(0,1)=rayon
         res(1,1)=stack(1,pstack)
         res(2,1)=stack(2,pstack)
         nbsol=1
         return
 
14     continue
c      ccntc cercle de centre en pstack=1 avec contrainte en pstack
         call ccntc(res(0,1),stack(0,1),stack(0,pstack),nbsol)
         return
 
15     continue
c        arc_rond centre en stack(1) + rayon (angle = 2*pi)
         res(0,1)=arc
         res(1,1)=stack(1,1)
         res(2,1)=stack(2,1)
         res(3,1)=res(1,1)+rayon
         res(4,1)=res(2,1)
         res(5,1)=2.*pi
         solut=1
         rais(solut)=1.
         nurf(gauche,solut)=0
         nurf1(gauche,solut)=0
         nurf2(gauche,solut)=0
         nurf(droit,solut)=0
         nurf1(droit,solut)=0
         nurf2(droit,solut)=0
         nbnd(solut)=2
         return
 
16     continue
c      acacnt arc de centre en stack(1),une contrainte en stack(2)
c        +  (angle | une contrainte en stack(3))
c        est utilise apres un call a ccntc et ambiguite
         if(solut.eq.nul)then
           call scrtch('ERREUR:acacnt:arc vide')
           return
         endif
         if(res(0,solut).lt.point)then
           call scrtch('ERREUR:acacnt:arc vide')
           solut=nul
           return
         endif
         i=mod(solut+1,16)+1
         res(0,i)=arc
         res(1,i)=res(1,solut)
         res(2,i)=res(2,solut)
         call ptgcc(pj,res(0,solut),stack(0,2),0.)
         res(3,i)=pj(1)
         res(4,i)=pj(2)
         if(pstack.eq.2)then
c          on prend l'angle qui est en radiants
           res(5,i)=angle
         else
c          on prend la deuxieme contrainte pour trouver l'angle,
c            (on tournera dans le sens positif)
           call ptgcc(pj,res(0,solut),stack(0,3),0.)
           ang1 = atang2( res(4,i)-res(2,i),res(3,i)-res(1,i))
           ang2 = atang2( pj(2)   -res(2,i),pj(1)   -res(1,i))
           ang2=ang2-ang1+2.*pi
           ang2 = mod(ang2,2.*pi)
           if(ang2.lt.0.)then
             ang2=2.*pi+ang2
           endif
           res(5,i)=ang2
         endif
         solut=i
         rais(solut)=1.
         nurf(gauche,solut)=0
         nurf1(gauche,solut)=0
         nurf2(gauche,solut)=0
         nurf(droit,solut)=0
         nurf1(droit,solut)=0
         nurf2(droit,solut)=0
         nbnd(solut)=2
         return
 
17     continue
c         acr8 appele apres cr8 et ambiguite_cr8.
c                on a les deux contraintes en pile stack
c                on cree un arc positif allant des contraintes 1 a 2 de
c           si une des deux contraintes est un point et si ce point
c           appartient a l'autre contrainte alors on cree un arc de (ang
         if(solut.eq.nul)then
           call scrtch('ERREUR:acr8:arc vide')
           return
         endif
         if(res(0,solut).lt.point)then
           call scrtch('ERREUR:acr8:arc vide')
           solut=nul
           return
         endif
         i=mod(solut+1,16)+1
         res(0,i)=arc
         res(1,i)=res(1,solut)
         res(2,i)=res(2,solut)
         call ptgcc(pj,res(0,solut),stack(0,1),0.)
         res(3,i)=pj(1)
         res(4,i)=pj(2)
         if(stack(0,1).eq.point.and.stack(0,2).ne.point)then
c          ce point est'il sur l'autre element de contrainte?
           dist2=dtp1xx(stack(0,1),stack(0,2))
           if(dist2.lt.eps)then
c            dans ce cas on utilise l'angle courant
c             (cas d'un point appartenant a l'autre element de contraint
c             (car dans ce cas on obtiendrait un angle de 0 ou 2*pi)
             res(5,i)=angle
             solut=i
             rais(solut)=1.
             nurf(gauche,solut)=0
             nurf1(gauche,solut)=0
             nurf2(gauche,solut)=0
             nurf(droit,solut)=0
             nurf1(droit,solut)=0
             nurf2(droit,solut)=0
             nbnd(solut)=2
             return
           endif
         elseif(stack(0,2).eq.point.and.stack(0,1).ne.point)then
c          ce point est'il sur l'autre element de contrainte?
           dist2=dtp1xx(stack(0,2),stack(0,1))
           if(dist2.lt.eps)then
c            dans ce cas on utilise l'angle courant
c             (cas d'un point appartenant a l'autre element de contraint
c             (car dans ce cas on obtiendrait un angle de 0 ou 2*pi)
             res(5,i)=angle
             solut=i
             rais(solut)=1.
             nurf(gauche,solut)=0
             nurf1(gauche,solut)=0
             nurf2(gauche,solut)=0
             nurf(droit,solut)=0
             nurf1(droit,solut)=0
             nurf2(droit,solut)=0
             nbnd(solut)=2
             return
           endif
         endif
 
c        on prend la deuxieme contrainte pour trouver l'angle,
c          (on tournera dans le sens positif)
         call ptgcc(pj,res(0,solut),stack(0,2),0.)
         ang1 = atang2( res(4,i)-res(2,i),res(3,i)-res(1,i))
         ang2 = atang2( pj(2)   -res(2,i),pj(1)   -res(1,i))
         ang2=ang2-ang1+2.*pi
         ang2 = mod(ang2,2.*pi)
         if(ang2.le.0.)then
           ang2=2.*pi+ang2
         endif
         res(5,i)=ang2
         solut=i
         rais(solut)=1.
         nurf(gauche,solut)=0
         nurf1(gauche,solut)=0
         nurf2(gauche,solut)=0
         nurf(droit,solut)=0
         nurf1(droit,solut)=0
         nurf2(droit,solut)=0
         nbnd(solut)=2
         return
 
18     continue
c        accc    (arc defini par 3 contraintes, apres ctgccc, on fait
c                 passer l'arc par les 3 points de tangence du cercle)
c                      (pttg(*,*,solut))
         if(solut.eq.nul)then
           call scrtch('ERREUR:accc:arc vide')
           return
         endif
         if(res(0,solut).lt.point)then
           call scrtch('ERREUR:accc:arc vide')
           solut=nul
           return
         endif
         i=mod(solut+1,16)+1
         res(0,i)=arc
c        centre
         res(1,i)=res(1,solut)
         res(2,i)=res(2,solut)
c        premier point
         res(3,i)=pttg(1,1,solut)
         res(4,i)=pttg(2,1,solut)
c        angle
         ang2=0.
         if(    pttg(1,1,solut).eq.pttg(1,2,solut)
     +     .and.pttg(2,1,solut).eq.pttg(2,2,solut))then
c          2 premiers points confondus ( demi cercle positif)
           ang3=pi
         elseif(pttg(1,1,solut).eq.pttg(1,2,solut)
     +     .and.pttg(2,1,solut).eq.pttg(2,2,solut))then
c          2 derniers points confondus ( demi cercle negatif)
           ang3=-pi
         elseif(pttg(1,1,solut).eq.pttg(1,3,solut)
     +     .and.pttg(2,1,solut).eq.pttg(2,3,solut))then
c          premier et dernier point confondus (arc d'angle 2*pi)
           ang3=2.*pi
         else
           ang1=atang2(pttg(2,1,solut)-res(2,i)
     +                ,pttg(1,1,solut)-res(1,i))
           ang2=atang2(pttg(2,2,solut)-res(2,i)
     +                ,pttg(1,2,solut)-res(1,i))-ang1
           ang3=atang2(pttg(2,3,solut)-res(2,i)
     +                ,pttg(1,3,solut)-res(1,i))-ang1
           ang2 = mod(ang2+4.*pi,2.*pi)
           ang3 = mod(ang3+4.*pi,2.*pi)
           if(ang2.lt.0.)then
             ang2=2.*pi+ang2
           endif
           if(ang3.lt.0.)then
             ang3=2.*pi+ang3
           endif
         endif
         res(5,i)=ang3
         if(ang2.gt.ang3)then
           res(5,i)=res(5,i)-2.*pi
         endif
         solut=i
         rais(solut)=1.
         nurf(gauche,solut)=0
         nurf1(gauche,solut)=0
         nurf2(gauche,solut)=0
         nurf(droit,solut)=0
         nurf1(droit,solut)=0
         nurf2(droit,solut)=0
         nbnd(solut)=2
         return
 
19     continue
c        cr8
         if(typcre.eq.droite.or.typcre.eq.segmen)then
           call cr8(stack(0,1),stack(0,2),droite,res(0,1),pttg(0,1,1)
     +             ,tnum,nbsol,angle,distan)
         else
           call cr8(stack(0,1),stack(0,2),rayon,res(0,1),pttg(0,1,1)
     +             ,tnum,nbsol,angle,distan)
         endif
         return
 
20     continue
c        adrcr8 arondi de rayon et 2 contraintes appele apres adcr8
c              donc l'arc est deja mis en res(*solut)
c              si les contraintes sont de type a ou s , on modifie
c              leurs extremitees dans la bd, sinon on ne fait rien
         if(padr(1).eq.nul.or.solut.eq.nul)then
           return
         endif
         if(bd(0,padr(1)).eq.arc.or.bd(0,padr(1)).eq.segmen)then
           call acnt(res(0,solut),bd(0,padr(1)))
         endif
         if(bd(0,padr(2)).eq.arc.or.bd(0,padr(2)).eq.segmen)then
           call acnt(res(0,solut),bd(0,padr(2)))
         endif
         return
 
21     continue
c        ctgccc      cercle defini par 3 contraintes
         call ctgccc(res(0,1),stack(0,1),stack(0,2),stack(0,3)
     +              ,pttg(0,1,1),tnum,nbsol)
         return
 
22     continue
c        itcc_cut  (on coupe les splines )
         gen=0
         goto 1200
 
23     continue
c        ellimination des degenerescences de bd(*,adr)
         call degen(adr)
         return
 
24     continue
c        creer_spline  apres alloc
         if(libre.eq.nul)then
           return
         endif
         adrspl=libre
         libre=nul
         bd(0,adrspl)=spline
c        nombre de points=0
         bd(1,adrspl)=0.
c        tete de liste des sommets = nil
         bd(2,adrspl)=nil
         raison(adrspl)=1.
         nuref(gauche,adrspl)=0
         nuref1(gauche,adrspl)=0
         nuref2(gauche,adrspl)=0
         nuref(droit,adrspl)=0
         nuref1(droit,adrspl)=0
         nuref2(droit,adrspl)=0
         nbnode(adrspl)=2
         return
 
25     continue
c        add_point_spline
         if(bd(1,adrspl).ge.mxpdef)then
           call scrtch('attention, trop de points sur cette spline')
           print*,'cnstr2:trop de points sur cette spline',bd(1,adrspl)
           libre=nul
           return
         endif
         tetspl=bd(2,adrspl)
         if(padr(pstack).eq.nul)then
           adr=libre
           bd(0,adr)=point
           bd(1,adr)=x
           bd(2,adr)=y
           nuref(gauche,adr)=0
           nuref(droit,adr)=0
         elseif(bd(0,padr(pstack)).ne.point)then
           adr=libre
           bd(0,adr)=point
           bd(1,adr)=stack(1,pstack)
           bd(2,adr)=stack(2,pstack)
           nuref(gauche,adr)=0
           nuref(droit,adr)=0
         elseif(bd(0,padr(pstack)).eq.point)then
           adr=padr(pstack)
           bd(0,libre)=vide  ! libere 
         else
           call scrtch('25: add_point_spline: cas non traite')
           return
         endif
         libre=nul
c        effacer l'ancienne spline
         call drawad(adrspl,-1)
c        afficher le nouveau point
         call drawad(adr,0)
         tetspl=appenx(tetspl,cons(adr,nil))
         bd(1,adrspl)=length(tetspl)
         bd(2,adrspl)=tetspl
         if(bd(1,adrspl).ge.2)then
c          tracer la nouvelle spline
           call drawad(adrspl,0)
         endif
         return
 
26     continue
c        complementaire_arc (adr)
         if(bd(0,adr).ne.arc)then
           return
         endif
         if(bd(5,adr).lt.0.)then
           bd(5,adr)=bd(5,adr)+2.*pi
         else
           bd(5,adr)=bd(5,adr)-2.*pi
         endif
c        on inverse le numero de ref
         i=nuref(gauche,adr)
         nuref(gauche,adr)=nuref(droit,adr)
         nuref(droit,adr)=i
c        on inverse les numeros de ref des extremitees
         i=nuref1(gauche,adr)
         nuref1(gauche,adr)=nuref1(droit,adr)
         nuref1(droit,adr)=i
         i=nuref2(gauche,adr)
         nuref2(gauche,adr)=nuref2(droit,adr)
         nuref2(droit,adr)=i
         return
 
27     continue
c        inverser arc ou segment ou spline
         call invers(adr)
         return
 
28     continue
c        retourner
         if(bd(0,adr).eq.arc)then
           bd(5,adr)=-bd(5,adr)
         elseif(bd(0,adr).eq.segmen)then
           bd(3,adr)=2.*bd(1,adr)-bd(3,adr)
           bd(4,adr)=2.*bd(2,adr)-bd(4,adr)
         endif
c        on inverse le numero de ref
         i=nuref(gauche,adr)
         nuref(gauche,adr)=nuref(droit,adr)
         nuref(droit,adr)=i
c        on inverse les numeros de ref des extremitees
         i=nuref1(gauche,adr)
         nuref1(gauche,adr)=nuref1(droit,adr)
         nuref1(droit,adr)=i
         i=nuref2(gauche,adr)
         nuref2(gauche,adr)=nuref2(droit,adr)
         nuref2(droit,adr)=i
         return
 
29     continue
c        couper l'element adr par stack(1)
         solut=1
c        effacer l'element
         call drawad(adr,-1)
         call cutpc(stack(0,1),adr,res(0,solut),rais(solut)
     +    ,nurf(1,solut),nurf1(1,solut),nurf2(1,solut),nbnd(solut))
         call degen(adr)
c        affichage partiel
         call drawad(adr,0)
         return
 
30     continue
c        couper_xx coupe (arc | segment |spline) par (arc | segment|spli
c        on a apres itcc: nbsol= nombre de solutions
c                         res(*,1:nbsol)=points d'intersections
c           le cas des spline a deja ete resolu
         if(nbsol.eq.0.or.libre.eq.nul)then
           return
         endif
c        on ne garde que les points d'intersections qui appartiennent
c         aux deux elements
         j=2
         do 3004 solut=1,nbsol
           if(.not.(testpx(res(0,solut),bd(0,padr(1)))
     +         .and.testpx(res(0,solut),bd(0,padr(2)))))then
             res(0,solut)=vide
           endif
3004     continue
c        pour touts les points d'intersections
c         print*,'cnstr2:nbsol=',nbsol
         do 3002 solut=1,nbsol
c           print*,'cnstr2:solut=',solut
c          pour touts les elements designes ou crees
           mjx=j
           do 3003 k=1,mjx
c             print*,'cnstr2:k=',k
c            on ne traite pas le cas des spline car elles ont ete
c             traitees par itspxx
             if(padr(k).ne.nul.and.bd(0,padr(k)).ne.vide
     +           .and.res(0,solut).ne.vide)then
               libre=alloc()
               adr=libre
               call drawad(padr(k),-1)
c               print*,'cnstr2:on coupe  adresse=',padr(k)
               call dumpad(padr(k))
               print*,'   par le point'
     +               ,res(0,solut),res(1,solut),res(2,solut)
               call cutpc(res(0,solut),padr(k),bd(0,libre),raison(libre)
     +        ,nuref(1,libre),nuref1(1,libre),nuref2(1,libre)
     +        ,nbnode(libre))
               call degen(padr(k))
               call degen(libre)
               if(bd(0,libre).ne.vide)then
c                on empile l'element cree
                 if(j.lt.16)then
                   j=j+1
                   padr(j)=libre
c                   print*,'cnstr2:on empile a l''adresse',libre
                   call drawad(libre,0)
c                   print*,'cnstr2: dump de libre'
c                   call dumpad(libre)
                    call drawad(libre,0)
                 else
                   call scrtch('overflow de padr dans couper_xx (30)')
                 endif
               endif
               call drawad(padr(k),0)
c               print*,'cnstr2:dump de padr(',k,')'
c               call dumpad(padr(k))
             endif
3003       continue
3002     continue
         return
 
31     continue
c        c_p
         typcre=point
         return
 
32     continue
c        c_d
         typcre=droite
         return
 
33     continue
c        c_c
         typcre=1.
         return
 
34     continue
c        c_s
         typcre=segmen
         return
 
35     continue
c        c_a
         typcre=arc
         return
 
36     continue
c        c_sp
         typcre=spline
         return
 
37     continue
c        read_points   lecture sur fichier de coordonnees de points et
c                      mise en bd
          call intext('Donner le nom du fichier de points:',32,namept,i)#FR
C         call intext('Give the file name of points:',32,namept,i)      #GB
         if(i.eq.0)goto 3777
         inquire (file=namept(1:i),exist=bool,opened=bool1)
         if(bool1.and.bool)then
           call scrtch('le fichier est deja ouvert?. changer de nom!')
           goto 37
         endif
         if(.not.bool)then
           call scrtch('le fichier n''existe pas?. changer de nom!')
           goto 37
         endif
         if(fouvri(nfpt,namept,' ',0).ne.0)then
           call scrtch('pb dans open de votre fichier, changer de nom!')
           goto 37
         endif
3799     continue
         libre=alloc()
         adr=libre
         if(libre.ne.nul)then
           solut=1
           bd(0,libre)=point
           read(nfpt,*,end=3788,err=3788) bd(1,libre),bd(2,libre)
           bd(3,libre)=0.
           bd(4,libre)=0.
           bd(5,libre)=0.
           raison(libre)=1.
           nuref(gauche,libre)=0.
           nuref1(gauche,libre)=0.
           nuref2(gauche,libre)=0.
           nuref(droit,libre)=0.
           nuref1(droit,libre)=0.
           nuref2(droit,libre)=0.
           nbnode(libre)=2
           call drawad(adr,0)
           goto 3799
         endif
3788     continue
         close (nfpt)
3777     continue
         return
 
38     continue
c        ajouter_points_intermediaires
         i=padr(1)
         j=nombre+2
         if(i.ne.nul)then
           if(bd(0,i).eq.point)then
              i=nul
           endif
         endif
         if(i.eq.nul)then
c          cas de 2 points
           res(0,1)=segmen
           res(1,1)=stack(1,1)
           res(2,1)=stack(2,1)
           res(3,1)=stack(1,2)
           res(4,1)=stack(2,2)
           call gnin(res(0,1),xc(1),yc(1),j,raport)
         else
           call gnin(bd(0,adr),xc(1),yc(1),j,raport)
         endif
c        creation des nombre points intermediaires
         do 3801 i=1,nombre
           libre=alloc()
           adr=libre
           if(adr.eq.nil)then
             return
           endif
           bd(0,libre)=point
           bd(1,libre)=xc(i)
           bd(2,libre)=yc(i)
           raison(libre)=1.
           nuref(gauche,libre)=0
           nuref1(gauche,libre)=0
           nuref2(gauche,libre)=0
           nuref(droit,libre)=0
           nuref1(droit,libre)=0
           nuref2(droit,libre)=0
           nbnode(libre)=2
           call drawad(libre,0)
3801     continue
         return
 
39     continue
c        c_idem_a
         solut=1
         res(0,solut)=stack(0,pstack)
         res(1,solut)=stack(1,pstack)
         res(2,solut)=stack(2,pstack)
         return
 
40     continue
c        <copies> teste si des copies sont encore a faire
         if(copies.le.0)then
c           print*,'cnstr2:<copies> renvoie faux'
           cnstr2=faux
           copies=nombre
         else
c           print*,'cnstr2:<copies> renvoie vrais. copies=',copies
           copies=copies-1
         endif
         return
 
41     continue
c        rotation de centre stack(*,1) + angle     de bd(*,adr)
         call rtbd(0,stack(0,1))
         return
 
42     continue
c        translation de stack(*,1) a stack(*,2)    de bd(*,adr)
         call rtbd(1,stack(0,1))
         return
 
43     continue
c        symetrie par rapport a stack(*,1)         de bd(*,adr)
         call rtbd(3,stack(0,1))
         return
 
44     continue
c        homothetie de centre stack(*,1) + raport  de bd(*,adr)
         call rtbd(2,stack(0,1))
         return
 
45     continue
c      contourage: on cree le contour sur l'element qui est en niveau 1
c        il est limite par le point savept et res(solut)
c        si c'est un arc, il est de sens positif (on peut le complemente
c         designant le menu complemente_arc
c        le resultat est dans res(solut=1)
         if(solut.eq.nul)then
           call scrtch('contourage: pas de solution')
           print*,'cnstr2:stack(1)=',(stack(i,1),i=0,5)
           print*,'cnstr2:stack(1)=',(stack(i,1),i=0,5)
           print*,'cnstr2:savept=',(savept(i),i=0,5)
         elseif(stack(0,1).gt.point)then
c          arc de centre stack(1), une contrainte en savept,
c                                  une contrainte en res(solut)
c           print*,'contour arc voir acacnt (16)',(stack(i,1),i=0,5)
           i=mod(solut+1,16)+1
           res(0,i)=arc
           res(1,i)=stack(1,1)
           res(2,i)=stack(2,1)
           res(3,i)=res(1,solut)
           res(4,i)=res(2,solut)
           ang1 = atang2( res(4,i) -res(2,i),res(3,i) -res(1,i))
           ang2 = atang2( savept(2)-res(2,i),savept(1)-res(1,i))
           ang2=ang2-ang1+2.*pi
           ang2 = mod(ang2,2.*pi)
           if(ang2.lt.0.)then
             ang2=2.*pi+ang2
           endif
           res(5,i)=ang2
           solut=i
         else
c           print*,'cnstr2:contour segment',(stack(i,1),i=0,5)
           i=mod(solut+1,16)+1
           res(0,i)=segmen
           res(1,i)=savept(1)
           res(2,i)=savept(2)
           res(3,i)=res(1,solut)
           res(4,i)=res(2,solut)
           solut=i
         endif
         if(solut.ne.nul)then
           rais(solut)=1.
           nurf(gauche,solut)=0
           nurf1(gauche,solut)=0
           nurf2(gauche,solut)=0
           nurf(droit,solut)=0
           nurf1(droit,solut)=0
           nurf2(droit,solut)=0
           nbnd(solut)=2
         endif
         return
 
46     continue
c        shift pour le contourage sauve le point d'intersection res(solu
         if(solut.eq.nul)then
           call scrtch('shift:solution nulle?')
c           print*,'cnstr2:shift:solution nulle?'
           savept(0)=vide
         elseif(res(0,solut).eq.point)then
c           print*,'cnstr2:shift:solution point'
           savept(0)=point
           savept(1)=res(1,solut)
           savept(2)=res(2,solut)
         elseif(res(0,solut).eq.arc)then
c           print*,'cnstr2:shift:solution arc'
           savept(0)=point
           savept(1)=res(3,solut)
           savept(2)=res(4,solut)
         elseif(res(0,solut).eq.segmen)then
c           print*,'cnstr2:shift:solution segment'
           savept(0)=point
           savept(1)=res(3,solut)
           savept(2)=res(4,solut)
         endif
c        puis on decale les elements de la pile stack de 1 vers le bas
         do 4601 i=1,2
           desig(1,i)=desig(1,i+1)
           desig(2,i)=desig(2,i+1)
           padr(i)=padr(i+1)
           do 4602 j=0,5
             stack(j,i)=stack(j,i+1)
4602       continue
4601     continue
         return
 
47     continue
c        changer_angle de bd(padr(1))
         call drawad(padr(1),-1)
         bd(5,padr(1))=angle
         adr=padr(1)
         return
 
48     continue
c        changer_rayon de bd(padr(1))
         call drawad(padr(1),-1)
         if(bd(0,padr(1)).gt.point)then
c          cercle
           bd(0,padr(1))=rayon
         else
c          arc
           dx=bd(3,padr(1))-bd(1,padr(1))
           dy=bd(4,padr(1))-bd(2,padr(1))
           dist=sqrt(dx*dx+dy*dy)
           dx=dx/dist
           dy=dy/dist
           bd(3,padr(1))=bd(1,padr(1))+dx*rayon
           bd(4,padr(1))=bd(2,padr(1))+dy*rayon
         endif
         adr=padr(1)
         return
 
49     continue
c        changer_point de bd(padr(1)) par stack(2)
         if(padr(1).eq.nul)then
           call scrtch('on ne peut changer un point immediat')
           adr=nul
           return
         endif
         call drawad(padr(1),-1)
         if(cnstr(1).eq.centre)then
           if(bd(0,padr(1)).eq.arc.or.bd(0,padr(1)).gt.point)then
             bd(1,padr(1))=stack(1,2)
             bd(2,padr(1))=stack(2,2)
           endif
         elseif(cnstr(1).eq.extrem)then
           if(bd(0,padr(1)).eq.segmen)then
             call extrm2(padr(1),xx1,yy1,xx2,yy2)
             if((xx1-desig(1,1))**2+(yy1-desig(2,1))**2.lt.
     +          (xx2-desig(1,1))**2+(yy2-desig(2,1))**2)then
               bd(1,padr(1))=stack(1,2)
               bd(2,padr(1))=stack(2,2)
             else
               bd(3,padr(1))=stack(1,2)
               bd(4,padr(1))=stack(2,2)
             endif
           elseif(bd(0,padr(1)).eq.arc)then
             call extrm2(padr(1),xx1,yy1,xx2,yy2)
             if((xx1-desig(1,1))**2+(yy1-desig(2,1))**2.lt.
     +          (xx2-desig(1,1))**2+(yy2-desig(2,1))**2)then
               bd(3,padr(1))=stack(1,2)
               bd(4,padr(1))=stack(2,2)
             else
               bd(3,padr(1))=stack(1,2)
               bd(4,padr(1))=stack(2,2)
               bd(5,padr(1))=-bd(5,padr(1))
             endif
           elseif(bd(0,padr(1)).eq.spline)then
             call extrm2(padr(1),xx1,yy1,xx2,yy2)
             if((xx1-desig(1,1))**2+(yy1-desig(2,1))**2.lt.
     +          (xx2-desig(1,1))**2+(yy2-desig(2,1))**2)then
c              premier point
               pt=bd(2,padr(1))
             else
c              dernier point
               pt=last(int(bd(2,padr(1))))
             endif
             bd(1,car(pt))=stack(1,2)
             bd(2,car(pt))=stack(2,2)
           endif
         elseif(cnstr(1).eq.plupro)then
           if(bd(0,padr(1)).eq.point)then
             do 4901 i=1,ptbd
               if(bd(0,i).eq.spline)then
                 pt=bd(2,i)
4902             continue
                 if(pt.ne.nil)then
                   if(car(pt).eq.padr(1))then
                     call drawad(i,-1)
                     bd(1,padr(1))=stack(1,2)
                     bd(2,padr(1))=stack(2,2)
                     call drawad(i,0)
                   endif
                   pt=cdr(pt)
                   goto 4902
                 endif
               endif
4901         continue
             bd(1,padr(1))=stack(1,2)
             bd(2,padr(1))=stack(2,2)
           endif
         endif
         adr=padr(1)
         return
 
50     continue
c        distance
         distan=numer
         call afetat
         return
 
51     continue
c        angle
         angle=numer*pi/180.
         call afetat
         return
 
52     continue
c        rayon
         rayon=abs(numer)
         if(rayon.eq.0.)then
           call scrtch('attention: rayon nul,on le rend =1.')
           rayon=1.
         endif
         call afetat
         return
 
53     continue
c        effacer
         call drawad(adr,-1)
         return
 
54     continue
c        rapport
         raport=abs(numer)
         call afetat
         return
 
55     continue
c        nombre
         nombre=numer
         copies=nombre
         call afetat
         return
 
56     continue
c      segment apres ambiguite_cr8, passe du resultat (solut) de type dr
c            au segment allant des contraintes stack(*,1) a stack(*,2)
         if(solut.eq.nul)then
           call scrtch('ERREUR:segment:segment vide')
           return
         endif
         if(res(0,solut).ne.droite)then
           call scrtch('ERREUR:segment:segment vide')
           solut=nul
           return
         endif
         i=mod(solut+1,16)+1
         res(0,i)=segmen
         if(stack(0,1).ge.point.and.stack(0,2).ge.point)then
c          deux contraintes arc | cercles (segment tangent)
           call ptgcc(pj,res(0,solut),stack(0,1),0.)
           res(1,i)=pj(1)
           res(2,i)=pj(2)
           if(     stack(0,1).eq.point
     +        .and.stack(0,2).gt.point
     +        .and.abs(sqrt( (stack(1,2)-stack(1,1))**2
     +                      +(stack(2,2)-stack(2,1))**2)-stack(0,2))
     +                 .lt.eps )then
c            la premiere contrainte est un point qui est sur l'autre
c            contrainte qui est un cercle
             call ptangc(stack(0,1),stack(0,2),padr(2),pj)
            elseif(stack(0,2).eq.point
     +        .and.stack(0,1).gt.point
     +        .and.abs(sqrt( (stack(1,1)-stack(1,2))**2
     +                      +(stack(2,1)-stack(2,2))**2)-stack(0,1))
     +                 .lt.eps )then
c            la deuxieme contrainte est un point qui est sur l'autre
c            contrainte qui est un cercle
             call ptangc(stack(0,2),stack(0,1),padr(1),pj)
           else
             call ptgcc(pj,res(0,solut),stack(0,2),0.)
           endif
         elseif(stack(0,1).eq.droite.and.stack(0,2).eq.droite)then
c          deux contraintes de droites
           call ptgcc(pj,res(0,solut),stack(0,1),0.)
           if(pj(0).ne.vide)then
             res(1,i)=pj(1)
             res(2,i)=pj(2)
             call ptgcc(pj,stack(0,2),res(0,solut),distan)
           else
c            contraintes paralleles
             if(bd(0,padr(1)).eq.segmen.and.bd(0,padr(2)).eq.segmen)
     +       then
               if(padr(1).eq.padr(2))then
                 pw(0)=point
                 pw(1)=bd(1,padr(1))
                 pw(2)=bd(2,padr(1))
                 call pjp1d(pj,pw,res(0,solut),0.)
                 res(1,i)=pj(1)
                 res(2,i)=pj(2)
                 pw(0)=point
                 pw(1)=bd(3,padr(1))
                 pw(2)=bd(4,padr(1))
                 call pjp1d(pj,pw,res(0,solut),0.)
               else
                 res(1,i)=(bd(1,padr(1))+bd(1,padr(2)))*0.5
                 res(2,i)=(bd(2,padr(1))+bd(2,padr(2)))*0.5
                 pj(0)=point
                 pj(1)=(bd(3,padr(1))+bd(3,padr(2)))*0.5
                 pj(2)=(bd(4,padr(1))+bd(4,padr(2)))*0.5
               endif
             else
               call scrtch('segment:construction impossible')
               res(0,i)=vide
             endif
           endif
         elseif(stack(0,1).eq.droite)then
c           print*,'cnstr2:res(solut) est // a stack(*,1) et est tangent
c     +           ,' a stack(*,2)'
           call ptgcc(pj,res(0,solut),stack(0,2),0.)
           res(1,i)=pj(1)
           res(2,i)=pj(2)
           call ptgcc(pj,stack(0,2),res(0,solut),distan)
         elseif(stack(0,2).eq.droite)then
c           print*,'cnstr2:res(solut) est // a stack(*,2) et est tangent
c     +           ,' a stack(*,1)'
           call ptgcc(pj,res(0,solut),stack(0,1),0.)
           res(1,i)=pj(1)
           res(2,i)=pj(2)
           call ptgcc(pj,stack(0,1),res(0,solut),distan)
         endif
         res(3,i)=pj(1)
         res(4,i)=pj(2)
         solut=i
         rais(solut)=1.
         nurf(gauche,solut)=0
         nurf1(gauche,solut)=0
         nurf2(gauche,solut)=0
         nurf(droit,solut)=0
         nurf1(droit,solut)=0
         nurf2(droit,solut)=0
         nbnd(solut)=2
         return
 
57     continue
c      tracer l'element pointe par adr
         call drawad(adr,0)
         return
 
58     continue
c      ambiguite_cr8 (leve de l'ambiguite si solutions multiples cas cr8
c        dans res   on a nbsol  resultats types
c        dans stack on a pstack elements de contrainte types
c        dans desig on a pstack points de designation des contraintes
c        dans pttg(0:5,2,i) on a les 2 points de tangence sur le cercle
c              solution (res(*,i) )
c        dans tnum(i) on a le numero de la solution (1...54)
         if(nbsol.eq.0)then
           call scrtch('BIZARRE, il n''y a pas de solution a votre' //
     +                 ' probleme?')
           solut=nul
           return
         endif
         if(nbsol.eq.1)then
           solut=1
           return
         endif
         dist=infini
         solut=nul
         pm(0)=point
         do 58001 i=1,nbsol
           dist2=0.
           if(pttg(0,1,i).eq.vide)then
c            on prend le milieu des points de designation
             pm(1)=(desig(1,1)+desig(1,2))/2.
             pm(2)=(desig(2,1)+desig(2,2))/2.
             dist2=abs(res(1,i)*pm(1)+res(2,i)*pm(2)+res(3,i))
           else
             if(pstack.ge.2)then
               k=pstack
             else
               k=1
             endif
             do 58002 j=1,k
               if(res(0,i).eq.droite)then
                 dist2=dist2+abs(res(1,i)*desig(1,j)
     +                          +res(2,i)*desig(2,j)+res(3,i))
               else
                 dist2=dist2+(desig(1,j)-pttg(1,j,i))**2
     +                      +(desig(2,j)-pttg(2,j,i))**2
               endif
58002        continue
             dist2=dist2/k
           endif
           if(dist2.lt.dist)then
             dist=dist2
             solut=i
           endif
58001    continue
c         do 58003 j=1,pstack
c           write(debugt,'(i1)')j
c           call txt2d('tg' // debugt,3,pttg(1,j,solut),pttg(2,j,solut))
c           call txt2d('ds' // debugt,3,desig(1,j),desig(2,j))
c58003    continue
         if(solut.eq.nul)then
           call scrtch('ERREUR:ambiguite_cr8:solut est nul')
           print*,'cnstr2:nbsol=',nbsol,(res(0,j),j=1,nbsol)
         endif
         return
 
59     continue
c        ambiguite_ccc (leve de l'ambiguite si solutions multiples cas c
c        dans res   on a nbsol  resultats types
c        dans stack on a pstack elements de contrainte types
c        dans desig on a pstack points de designation des contraintes
c        dans pttg(0:5,3,i) on a les 3 points de tangence sur le cercle
c              solution (res(*,i) )
c        dans tnum(i) on a le numero de la solution (1...54)
         solut=nul
         if(nbsol.eq.1)then
           solut=1
           return
         endif
c        on recherche la solution dont les points de designation
c        sont les plus proche des points de tangence
         dist=infini
         do 59001 i=1,nbsol
           dist2=0.
           do 59002 j=1,pstack
             dist2=dist2+(desig(1,j)-pttg(1,j,i))**2+
     +                   (desig(2,j)-pttg(2,j,i))**2
59002      continue
           dist2=dist2/pstack
           if(dist2.lt.dist)then
             dist=dist2
             solut=i
           endif
59001    continue
c         do 59003 j=1,pstack
c           write(debugt,'(i1)')j
c           call txt2d('tg' // debugt,3,pttg(1,j,solut),pttg(2,j,solut))
c           call txt2d('ds' // debugt,3,desig(1,j),desig(2,j))
c59003    continue
         if(solut.eq.nul)then
           call scrtch('ERREUR:ambiguite_ccc:solut est nul')
           print*,'cnstr2:nbsol=',nbsol,(res(0,j),j=1,nbsol)
         endif
         return
 
60     continue
c        pas_compris
          call scrtch('On n''a rien compris!')                          #FR
C         call scrtch('We do not understand!')                          #GB
         return
 
61     continue
c        ajouter_p_spline
c        en pstack=1 on a la spline
c        en pstack=2 on a le point
c        effacer la spline
         call drawad(padr(1),-1)
c        recherche du segment de la spline le plus proche du point
         dist=dtp1sp(bd(0,padr(2)),padr(1),pt)
c        on trace le point
         call drawad(padr(2),0)
c        on rajoute le point
         cdr(pt)=cons(padr(2),cdr(pt))
         adr=padr(1)
         return
 
62     continue
c        ajouter_coord_spline
c        en pstack=1 on a la spline
c        en pstack=2 on a le point (coord) alloc a deja ete appelle
         bd(0,libre)=point
         bd(1,libre)=stack(1,2)
         bd(2,libre)=stack(2,2)
c        effacer la spline
         call drawad(padr(1),-1)
c        recherche du segment de la spline le plus proche du point
         dist=dtp1sp(bd(0,libre),padr(1),pt)
c        on trace le point
         call drawad(libre,0)
c        on rajoute le point
         cdr(pt)=cons(libre,cdr(pt))
         libre=nul
         adr=padr(1)
         return
 
63     continue
c        fondre_2_segments
c        on a les 2 segments en pile
         if(padr(1).eq.padr(2))then
           call scrtch('on ne peut fondre un element avec lui meme')
           adr=nul
         else
           adr=fndrs(padr(1),padr(2))
         endif
         return
 
64     continue
c        fondre_2_arcs
c        on a les 2 arcs en pile
         if(padr(1).eq.padr(2))then
           call scrtch('on ne peut fondre un element avec lui meme')
           adr=nul
         else
           adr=fndra(padr(1),padr(2))
         endif
         return
 
65     continue
c        fondre_2_splines
c        on a les 2 splines en pile
         if(padr(1).eq.padr(2))then
           call scrtch('on ne peut fondre un element avec lui meme')
           adr=nul
         else
           adr=fndrsp(padr(1),padr(2))
         endif
         return
 
66     continue
c        arc_idem_c
         solut=1
         res(0,solut)=arc
         res(1,solut)=stack(1,pstack)
         res(2,solut)=stack(2,pstack)
         res(3,solut)=stack(1,pstack)+stack(0,pstack)
         res(4,solut)=stack(2,pstack)
         res(5,solut)=2.*pi
         return
 
67     continue
c        mark1
         if(numenu.eq.numn)then
           call menumk(numn,mkcas1,unmark)
           call menumk(numn,mkcas2,unmark)
           call menumk(numn,mkcas3,unmark)
           mkcas1=nucase
           call menumk(numn,mkcas1,vmark)
         endif
       return
 
68     continue
c        umark1
         if(numenu.eq.numn)then
           call menumk(numn,mkcas1,unmark)
           call menumk(numn,mkcas2,unmark)
           call menumk(numn,mkcas3,unmark)
         endif
       return
 
69     continue
c        mark2
         if(numenu.eq.numn)then
           call menumk(numn,mkcas2,unmark)
           call menumk(numn,mkcas3,unmark)
           mkcas2=nucase
           call menumk(numn,mkcas2,vmark)
         endif
       return
 
70     continue
c        umark2
         if(numenu.eq.numn)then
           call menumk(numn,mkcas2,unmark)
           call menumk(numn,mkcas3,unmark)
         endif
       return
 
71     continue
c        mark3
         if(numenu.eq.numn)then
           call menumk(numn,mkcas3,unmark)
           mkcas3=nucase
           call menumk(numn,mkcas3,vmark)
         endif
       return
 
72     continue
c        umark3
         if(numenu.eq.numn)then
           call menumk(numn,mkcas3,unmark)
         endif
       return
 
73     continue
c        interpolation_segments
         k=min(nombre+2,mxnode/2)
         j =min(k,nombre)
c        prends les extremitees  1 des 2 segments
         res(0,1)=segmen
         res(1,1)=bd(1,padr(1))
         res(2,1)=bd(2,padr(1))
         res(3,1)=bd(1,padr(2))
         res(4,1)=bd(2,padr(2))
         call gnin(res(0,1),xc(1),yc(1),k,raport)
c        prends les extremitees  2 des 2 segments
         res(0,1)=segmen
         res(1,1)=bd(3,padr(1))
         res(2,1)=bd(4,padr(1))
         res(3,1)=bd(3,padr(2))
         res(4,1)=bd(4,padr(2))
         call gnin(res(0,1),xc(1+j),yc(1+j),k,raport)
c        creation des j segments intermediaires
         do 7301 i=1,j
           libre=alloc()
           adr=libre
           if(adr.eq.nil)then
             return
           endif
           bd(0,libre)=segmen
           bd(1,libre)=xc(i)
           bd(2,libre)=yc(i)
           bd(3,libre)=xc(i+j)
           bd(4,libre)=yc(i+j)
           raison(libre)       =raison(padr(1))
           nuref(gauche,libre) =nuref (gauche,padr(1))
           nuref1(gauche,libre)=nuref1(gauche,padr(1))
           nuref2(gauche,libre)=nuref2(gauche,padr(1))
           nuref(droit,libre)  =nuref (droit,padr(1))
           nuref1(droit,libre) =nuref1(droit,padr(1))
           nuref2(droit,libre) =nuref2(droit,padr(1))
           nbnode(libre)       =nbnode(padr(1))
           call drawad(libre,0)
7301     continue
         return
 
74     continue
c        interpolation_splines
c        ont'elles meme nombre de points 
         if( bd(1,padr(1)).ne.bd(1,padr(2)) )then
            call scrtch('splines n''ayant pas le meme nombre de points')
            return
         endif
         k=min(nombre+2,mxnode/nint(bd(1,padr(1))) )
         j =min(k,nombre)
         pt1=bd(2,padr(1))
         pt=bd(2,padr(2))
         i=0
7402     continue
         if(pt.ne.nil)then
           res(0,1)=segmen
           res(1,1)=bd(1,car(pt1))
           res(2,1)=bd(2,car(pt1))
           res(3,1)=bd(1,car(pt))
           res(4,1)=bd(2,car(pt))
           call gnin(res(0,1),xc(i*j+1),yc(i*j+1),k,raport)
           i=i+1
           pt1=cdr(pt1)
           pt=cdr(pt)
           goto 7402
         endif
c        creation des j splines intermediaires
         k=bd(1,padr(1))
         do 7401 i=1,j
           libre=alloc()
           if(libre.eq.nil)then
             return
           endif
           adrspl=libre
           tetspl=nil
           raison(adrspl)       =raison(padr(1))
           nuref(gauche,adrspl) =nuref (gauche,padr(1))
           nuref1(gauche,adrspl)=nuref1(gauche,padr(1))
           nuref2(gauche,adrspl)=nuref2(gauche,padr(1))
           nuref(droit,adrspl)  =nuref (droit,padr(1))
           nuref1(droit,adrspl) =nuref1(droit,padr(1))
           nuref2(droit,adrspl) =nuref2(droit,padr(1))
           nbnode(adrspl)       =nbnode(padr(1))
c          on met les points de definitions de la spline
           do 7403 ii=1,k
             libre=alloc()
             if(libre.eq.nil)then
               return
             endif
             bd(0,libre)=point
             bd(1,libre)=xc((i-1)+(ii-1)*j+1)
             bd(2,libre)=yc((i-1)+(ii-1)*j+1)
             tetspl=appenx(tetspl,cons(libre,nil))
7403       continue
           bd(0,adrspl)=spline
           bd(1,adrspl)=length(tetspl)
           bd(2,adrspl)=tetspl
           call drawad(adrspl,0)
7401     continue
         return

75     continue
COLD -- VERSION 
C-OLDc        interpolation_arcs
C-OLD         k=min(nombre+2,mxnode/2)
C-OLD         j =min(k,nombre)
C-OLDc        prends les extremitees  1 des 2 arcs
C-OLD         res(0,1)=segmen
C-OLD         res(1,1)=bd(3,padr(1))
C-OLD         res(2,1)=bd(4,padr(1))
C-OLD         res(3,1)=bd(3,padr(2))
C-OLD         res(4,1)=bd(4,padr(2))
C-OLD         call gnin(res(0,1),xc(1),yc(1),k,raport)
C-OLDc        prends les milieux des 2 arcs
C-OLD         res(0,1)=segmen
C-OLD         i=padr(1)
C-OLD         ang1=bd(5,i)*0.5
C-OLD         dx=bd(3,i)-bd(1,i)
C-OLD         dy=bd(4,i)-bd(2,i)
C-OLD         res(1,1)=bd(1,i)+dx*cos(ang1) - dy*sin(ang1)
C-OLD         res(2,1)=bd(2,i)+dx*sin(ang1) + dy*cos(ang1)
C-OLD         i=padr(2)
C-OLD         ang1=bd(5,i)*0.5
C-OLD         dx=bd(3,i)-bd(1,i)
C-OLD         dy=bd(4,i)-bd(2,i)
C-OLD         res(3,1)=bd(1,i)+dx*cos(ang1) - dy*sin(ang1)
C-OLD         res(4,1)=bd(2,i)+dx*sin(ang1) + dy*cos(ang1)
C-OLD         call gnin(res(0,1),xc(1+j),yc(1+j),k,raport)
C-OLDc        prends les extremitees 2 des 2 arcs
C-OLD         i=padr(1)
C-OLD         ang1=bd(5,i)
C-OLD         dx=bd(3,i)-bd(1,i)
C-OLD         dy=bd(4,i)-bd(2,i)
C-OLD         res(1,1)=bd(1,i)+dx*cos(ang1) - dy*sin(ang1)
C-OLD         res(2,1)=bd(2,i)+dx*sin(ang1) + dy*cos(ang1)
C-OLD         i=padr(2)
C-OLD         ang1=bd(5,i)
C-OLD         dx=bd(3,i)-bd(1,i)
C-OLD         dy=bd(4,i)-bd(2,i)
C-OLD         res(3,1)=bd(1,i)+dx*cos(ang1) - dy*sin(ang1)
C-OLD         res(4,1)=bd(2,i)+dx*sin(ang1) + dy*cos(ang1)
C-OLD         call gnin(res(0,1),xc(1+2*j),yc(1+2*j),k,raport)
C-OLDc        creation des j arcs intermediaires passant par i,i+j,i+2*j
C-OLD         do 7501 i=1,j
C-OLD           libre=alloc()
C-OLD           adr=libre
C-OLD           if(adr.eq.nil)then
C-OLD             return
C-OLD           endif
C-OLD           rais(1)=xc(i)
C-OLD           rais(2)=yc(i)
C-OLD           rais(3)=xc(i+j)
C-OLD           rais(4)=yc(i+j)
C-OLD           rais(5)=xc(i+2*j)
C-OLD           rais(6)=yc(i+2*j)
C-OLD           call arc3p(rais(1),rais(3),rais(5),bd(1,libre))
C-OLD           bd(0,libre)=arc
C-OLD           raison(libre)       =raison(padr(1))
C-OLD           nuref(gauche,libre) =nuref (gauche,padr(1))
C-OLD           nuref1(gauche,libre)=nuref1(gauche,padr(1))
C-OLD           nuref2(gauche,libre)=nuref2(gauche,padr(1))
C-OLD           nuref(droit,libre)  =nuref (droit,padr(1))
C-OLD           nuref1(droit,libre) =nuref1(droit,padr(1))
C-OLD           nuref2(droit,libre) =nuref2(droit,padr(1))
C-OLD           nbnode(libre)       =nbnode(padr(1))
C-OLD           call drawad(libre,0)
C-OLD7501     continue
C--- NEW VERSION F. Hecht --------
c        interpolation_arcs
         k=nombre+2
c        calcule de ext arc et mileux ---
c         res(0,1)=segmen
c        les extermite 1 
         i=padr(1)
         ang2=bd(5,i)*0.5
         ang3=bd(5,i)
         dx=bd(3,i)-bd(1,i)
         dy=bd(4,i)-bd(2,i)
         res(1,1)=bd(3,i)
         res(2,1)=bd(4,i)
         res(1,2)=bd(1,i)+dx*cos(ang2) - dy*sin(ang2)
         res(2,2)=bd(2,i)+dx*sin(ang2) + dy*cos(ang2)
         res(1,3)=bd(1,i)+dx*cos(ang3) - dy*sin(ang3)
         res(2,3)=bd(2,i)+dx*sin(ang3) + dy*cos(ang3)
         i=padr(2)
         ang2=bd(5,i)*0.5
         ang3=bd(5,i)
         dx=bd(3,i)-bd(1,i)
         dy=bd(4,i)-bd(2,i)
         res(3,1)=bd(3,i)
         res(4,1)=bd(4,i)
         res(3,2)=bd(1,i)+dx*cos(ang2) - dy*sin(ang2)
         res(4,2)=bd(2,i)+dx*sin(ang2) + dy*cos(ang2)
         res(3,3)=bd(1,i)+dx*cos(ang3) - dy*sin(ang3)
         res(4,3)=bd(2,i)+dx*sin(ang3) + dy*cos(ang3)
         call draws(res(0,1))
         call draws(res(0,2))
         call draws(res(0,3))
         if(abs(raport-1).le.0.001)then
            rapp = 1./ (nombre+1)
         else
            rapp=(raport-1.)/((raport**(nombre+1))-1.)
         endif
         res(0,1) = point
         res(0,2) = point
         res(0,3) = point
         res(1,4) = ( res(3,1)-res(1,1) )* rapp
         res(2,4) = ( res(4,1)-res(2,1) )* rapp
         res(1,5) = ( res(3,2)-res(1,2) )* rapp
         res(2,5) = ( res(4,2)-res(2,2) )* rapp
         res(1,6) = ( res(3,3)-res(1,3) )* rapp
         res(2,6) = ( res(4,3)-res(2,3) )* rapp
         res(0,4) = ( raison(padr(2)) - raison(padr(1)) )* rapp
         res(0,5) = ( nbnode(padr(2)) - nbnode(padr(1)) )* rapp
         res(4,4) = raison(padr(1))
         res(5,5) = nbnode(padr(1))
c--------------
         do 7501 i=1,nombre
           res(1,1) = res(1,1) + res(1,4)
           res(2,1) = res(2,1) + res(2,4)
           res(1,2) = res(1,2) + res(1,5)
           res(2,2) = res(2,2) + res(2,5)
           res(1,3) = res(1,3) + res(1,6)
           res(2,3) = res(2,3) + res(2,6)
           res(4,4) = res(4,4) + res(0,4)
           res(4,4) = res(4,4) + res(0,4)
           res(5,5) = res(5,5) + res(0,5)
           bool1= drawp(res(0,1))
           bool1= drawp(res(0,2))
           bool1= drawp(res(0,3))
c------------
           res(1,4) = res(1,4) * raport
           res(2,4) = res(2,4) * raport
           res(1,5) = res(1,5) * raport
           res(2,5) = res(2,5) * raport
           res(1,6) = res(1,6) * raport
           res(2,6) = res(2,6) * raport
           res(0,4) = res(0,4) * raport
           res(0,5) = res(0,5) * raport
           libre=alloc()
           adr=libre
           if(adr.eq.nil)then
             return
           endif
           epsr = max(abs(res(1,1)),abs(res(2,1)),
     +                abs(res(1,2)),abs(res(2,2)),
     +                abs(res(1,3)),abs(res(2,3))) * 0.001

           if(  abs(res(1,1)-res(1,2)).lt.epsr
     +     .and.abs(res(2,1)-res(2,2)).lt.epsr        )then
c               2 premiers points confondus ( demi cercle positif)
                ang3=pi
             bd(0,libre) = arc
             bd(1,libre) = (res(1,1)+res(1,3))*.5
             bd(2,libre) = (res(2,1)+res(2,3))*.5
             bd(3,libre) = res(1,1)
             bd(4,libre) = res(2,1)
             bd(5,libre) = ang3
           elseif( abs(res(1,3)-res(1,2)).lt.epsr
     +     .and.   abs(res(2,3)-res(2,2)).lt.epsr      )then
c               2 derniers points confondus ( demi cercle negatif)
                ang3=-pi
             bd(0,libre) = arc
             bd(1,libre) = (res(1,1)+res(1,3))*.5
             bd(2,libre) = (res(2,1)+res(2,3))*.5
             bd(3,libre) = res(1,1)
             bd(4,libre) = res(2,1)
             bd(5,libre) = ang3
           elseif( abs(res(1,3)-res(1,1)).lt.epsr
     +     .and.   abs(res(2,3)-res(2,1)).lt.epsr       )then
c               premier et dernier point confondus (arc d'angle 2*pi)
                ang3=2.*pi
             bd(0,libre) = arc
             bd(1,libre) = (res(1,1)+res(1,2))*.5
             bd(2,libre) = (res(2,1)+res(2,2))*.5
             bd(3,libre) = res(1,1)
             bd(4,libre) = res(2,1)
             bd(5,libre) = ang3
           else
            call ctgccc(res(0,7),res(0,1),res(0,2),res(0,3)
     +              ,pttg(0,1,1),tnum,nbsol)
            if(nbsol.ge.1.and.res(0,7).gt.0) then
             bd(0,libre) = arc
             bd(1,libre) = res(1,7)
             bd(2,libre) = res(2,7)
             bd(3,libre) = res(1,1)
             bd(4,libre) = res(2,1)
             ang2=0.
             ang1=atang2(res(2,1)-res(2,7)
     +                  ,res(1,1)-res(1,7))
             ang2=atang2(res(2,2)-res(2,7)
     +                  ,res(1,2)-res(1,7))-ang1
             ang3=atang2(res(2,3)-res(2,7)
     +                  ,res(1,3)-res(1,7))-ang1
c            print *,ang2,ang3
             ang2 = mod(ang2+4.*pi,2.*pi)
             ang3 = mod(ang3+4.*pi,2.*pi)
             if(ang2.lt.0.)then
                ang2=2.*pi+ang2
             endif
             if(ang3.lt.0.)then
               ang3=2.*pi+ang3
             endif
c            print *,ang2,ang3
             if(ang2.gt.ang3)then
                ang3=ang3-2*pi
             endif
             bd(5,libre)=ang3
            else
             print *,' ERREUR construction arc3p --> segment ? '
             print *, res(1,1),res(2,1)
             print *, res(1,2),res(2,2)
             print *, res(1,3),res(2,3)
             bd(0,libre) = segmen
             bd(1,libre) = res(1,1)
             bd(2,libre) = res(2,1)
             bd(3,libre) = res(1,3)
             bd(4,libre) = res(2,3)
            endif
           endif
           raison(libre)       = res(4,4)
           nuref(gauche,libre) =nuref (gauche,padr(1))
           nuref1(gauche,libre)=nuref1(gauche,padr(1))
           nuref2(gauche,libre)=nuref2(gauche,padr(1))
           nuref(droit,libre)  =nuref (droit,padr(1))
           nuref1(droit,libre) =nuref1(droit,padr(1))
           nuref2(droit,libre) =nuref2(droit,padr(1))
           nbnode(libre)       = nint(res(5,5))
           call drawad(libre,0)
7501     continue
C----  FIN NEW VERSION -----
         return
76       continue
c          d_idem_s    droite sur un segment          
         solut=1
         res(0,solut)=stack(0,pstack)
         res(1,solut)=stack(1,pstack)
         res(2,solut)=stack(2,pstack)
         res(3,solut)=stack(3,pstack)
         res(4,solut)=stack(4,pstack)
         res(5,solut)=stack(5,pstack)
         return


       end
