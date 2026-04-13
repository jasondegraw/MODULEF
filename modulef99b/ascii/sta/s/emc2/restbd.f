      subroutine restbd(etiq)
      integer etiq
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
       character type*16
       integer nrfg,nrf1g,nrf2g
       integer nrfd,nrf1d,nrf2d
 
       integer i,j,pt1,ptcomp,ptdomn,nbcomp,nbptin,nusd
       integer count,adbd,typeco,nuextr,refbd,pt,debut
       real dx,dy,cx,cy
       character sensco*6,buf*130
       integer chaine
c
       if(appli.eq.apli2.or.appli.eq.apli3)then
         if(sdomn.ne.nil)then
           call scrtch('IL Y A DEJA UNE BD, on perd les domaines')
           if(appli.eq.apli2)then
             call bd2bd
           elseif(appli.eq.apli3)then
             call bd3bd
           endif
         endif
         comp=nil
         sdomn=nil
         link=nil
         finbd = 0
         finbd3 =0
       else
         call scrtch('RESTBD:ATTENTION RESTAURATION DE BD SANS'
     +          //   ' LES DOMAINES')
       endif
       count=0
 
c      lecture de la premiere carte commentaire
       read(etiq,*,err=3,end=2)buf
 
       i=ptbd
       debut=ptbd
1      continue
       i=i+1
5      continue
       read(etiq,*,err=3,end=2)type,chaine
     +       ,bd(0,i),bd(1,i),bd(2,i),bd(3,i),bd(4,i),bd(5,i)
     +       ,nbnode(i),raison(i),nrfg,nrfd,nrf1g,nrf1d,nrf2g,nrf2d
     +       ,fissur(i)
 
       if(i.gt.mxbd) then
        call scrtch('RESTBD: LA BD EST PLEINE!... ')
        goto 2
       endif
 
       if(   type.eq.'POINT'
     +   .or.type.eq.'DROITE'
     +   .or.type.eq.'CERCLE'
     +   .or.type.eq.'ARC'
     +   .or.type.eq.'SEGMENT'
     +   )then
         nuref(gauche,i)=nrfg
         nuref1(gauche,i)=nrf1g
         nuref2(gauche,i)=nrf2g
         nuref(droit,i)=nrfd
         nuref1(droit,i)=nrf1d
         nuref2(droit,i)=nrf2d
         adjabd(i)=nil
         adp1(i)=nil
         adp2(i)=nil
         goto 1
       elseif(type.eq.'SPLINE')then
         nuref(gauche,i)=nrfg
         nuref1(gauche,i)=nrf1g
         nuref2(gauche,i)=nrf2g
         nuref(droit,i)=nrfd
         nuref1(droit,i)=nrf1d
         nuref2(droit,i)=nrf2d
         adjabd(i)=nil
         adp1(i)=nil
         adp2(i)=nil
         pt1=nil
         do 100 j=1,int(bd(1,i))
           read(etiq,*,err=3,end=2)adbd
c          on tient compte du deplacement du a une bd initialement non v
           adbd=adbd+debut
           if(last(pt1).ne.nil)then
             cdr(last(pt1))=cons(adbd,nil)
           else
             bd(2,i)=cons(adbd,nil)
             pt1=bd(2,i)
           endif
100      continue
         goto 1
 
       elseif(type.eq.'DOMAINE')then
         nbcomp=bd(0,i)
         nbptin=bd(1,i)
         nusd=bd(2,i)
         if((appli.eq.apli2.or.appli.eq.apli3).and.count.eq.0)then
c          on met ptbd dans count pour faire d'une pierre deux coups
           ptbd=i-1
           count=ptbd
c          calcul de la boite de travail et du eps
           call qboite
c          on converti la bd en bd2
           typebd=const
           call bdbd2
           i=finbd+1
         endif
         if(appli.eq.apli2.or.appli.eq.apli3)then
           call addomn(ptdomn)
           car(caaar(ptdomn))=nusd
         endif
         do 11 j=1,nbcomp
           read(etiq,*,err=3,end=2)adbd,sensco
           if(sensco.eq.'GAUCHE')then
             typeco=gauche
           else
             typeco=droit
           endif
           if(appli.eq.apli2.or.appli.eq.apli3)then
             ptcomp=comp
13           continue
             if(ptcomp.ne.nil)then
               refbd=car(car(ptcomp))
               nuextr=cdr(car(ptcomp))
14             continue
               if(refbd.ne.adbd+debut.or.nuextr.ne.typeco)then
                 pt=conx(nuextr,refbd)
                 nuextr=cnx(nuextr,refbd)
                 refbd=pt
                 if(refbd.ne.caar(ptcomp).or.nuextr.ne.cdar(ptcomp))then
c                  element suivant dans la composante ptcomp
                   goto 14
                 endif
               else
c                on a trouver l'element
c                on met la composante en fin de liste des composantes du
                 if(cdr(car(ptdomn)).eq.nil)then
                   cdr(car(ptdomn))=cons(ptcomp,nil)
                 else
                   cdr(last(cdar(ptdomn)))=cons(ptcomp,nil)
                 endif
c                composante suivante du domaine
                 goto 11
               endif
c              composante suivante dans la liste de toutes les composant
               ptcomp=cdr(ptcomp)
               goto 13
             endif
c            on a parcouru toutes les composantes et on a rien trouve
             call scrtch('ERREUR: L''ELEMENT N''APPARTIENT A AUCUNE'
     +              // ' COMPOSANTE?....')
             print*,'ADBD=',adbd,' TYPECO=',typeco,' SENSCO=',sensco
             print*,'TYPE=',type
             goto 1
           endif
11       continue
 
         do 12 j=1,nbptin
           read(etiq,*,err=3,end=2)adbd,sensco
           if(appli.eq.apli2.or.appli.eq.apli3)then
c            on tient compte du deplacement du a une bd initialement non
             adbd=adbd+debut
c            on le met en fin de liste des elements interieurs du domain
             if(cdr(caar(ptdomn)).eq.nil)then
               cdr(caar(ptdomn))=cons(adbd,nil)
             else
               cdr(last(cdaar(ptdomn)))=cons(adbd,nil)
             endif
           endif
12       continue
 
       elseif(type.eq.'TRIANGLE'
     +       .or.type.eq.'QUADRANGLE'
     +       .or.type.eq.'BANDE'
     +       )then
c        triangle ou quadrangle
         if(appli.eq.apli2.or.appli.eq.apli3)then
           pt1=cdaaar(ptdomn)
           car(pt1)=bd(0,i)
           car(cdr(pt1))=bd(1,i)
           car(cddr(pt1))=bd(2,i)
           car(cdddr(pt1))=bd(3,i)
           car(cddddr(pt1))=bd(4,i)
           if(type.ne.'TRIANGLE')then
c            on tient compte du deplacement
             car(cdr(pt1))      = car(cdr(pt1))    + debut
             car(cddr(pt1))     = car(cddr(pt1))   + debut
             if(type.eq.'BANDE') then
              car(cdddr(pt1))   = car(cdddr(pt1))  + debut
              car(cddddr(pt1)) = car(cddddr(pt1)) + debut
             endif
           endif
         endif
 
       elseif(type.eq.'ECHELLE')then
         echel=bd(0,i)
       elseif(type.eq.'RAYON')then
         rayon=bd(0,i)
       elseif(type.eq.'ANGLE')then
         angle=bd(0,i)
       elseif(type.eq.'DISTANCE')then
         distan=bd(0,i)
       elseif(type.eq.'RAPPORT')then
         raport=bd(0,i)
       elseif(type.eq.'NOMBRE')then
         nombre=bd(0,i)
       elseif(type.eq.'NUREF')then
         nureff=bd(0,i)
       elseif(type.eq.'NB_INTERVALS')then
         nbintr=bd(0,i)
       elseif(type.eq.'RAISON')then
         raisoo=bd(0,i)
       elseif(type.eq.'NUDSD')then
         nudsd=bd(0,i)
       elseif(type.eq.'MASQUE')then
         masque(1)=bd(0,i)
         masque(2)=bd(1,i)
         masque(3)=bd(2,i)
         masque(4)=bd(3,i)
         if(masque(1).ge.masque(2))then
           masque(2)=masque(1)+1.
         endif
         if(masque(3).ge.masque(4))then
           masque(4)=masque(3)+1.
         endif
       else
c        sinon:
         call scrtch('RESTBD:ON NE COMPREND PAS CE QUE L''ON A LU')
         print*,'RESTBD:ON A LU:',type,chaine
     +       ,bd(0,i),bd(1,i),bd(2,i),bd(3,i),bd(4,i),bd(5,i)
     +       ,nbnode(i),raison(i),nrfg,nrfd,nrf1g,nrf1d,nrf2g,nrf2d
         bd(0,i)=vide
       endif
c      on lit la suite sans incrementer i
       goto 5
 
3      continue
        call scrtch('RESTBD:ERREUR DE LECTURE EN RESTAURATION DE BD')
        print *,'RESTBD:IL Y A UNE ERREUR DE LECTURE EN ',i
     +         ,' TYPE=',type,' CHAINE=',chaine
        goto 1
 
2      continue
       if((appli.eq.apli2.or.appli.eq.apli3).and.count.eq.0)then
c        on n'a pas trouver de domaine, donc on n'a pas converti la bd e
         count=ptbd
         ptbd=i-1
c        calcul de la boite de travail et du eps
         call qboite
         typebd=const
         call bdbd2
       elseif(appli.eq.const)then
         ptbd=i-1
       endif
c
c      ajustage du masque (si on a change d'ecran)
c
       dx=(fentre(2)-fentre(1))/echel
       dy=(fentre(4)-fentre(3))/echel
       cx=(masque(1)+masque(2))/2.
       cy=(masque(3)+masque(4))/2.
       masque(1)=cx-dx/2.
       masque(2)=cx+dx/2.
       masque(3)=cy-dy/2.
       masque(4)=cy+dy/2.
       do 999 i=0,mxmsq
         pmsq(1,i)=masque(1)
         pmsq(2,i)=masque(2)
         pmsq(3,i)=masque(3)
         pmsq(4,i)=masque(4)
999    continue
       end
