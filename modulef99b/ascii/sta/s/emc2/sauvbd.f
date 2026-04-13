      subroutine  sauvbd(etiq)
      integer etiq
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer i,ptdomn,pt1,nbcomp,nbptin
      integer depl,mxchai
      character  type*16
      integer nrfg,nrf1g,nrf2g
      integer nrfd,nrf1d,nrf2d

c     dans work on a le numero de l'element
c                   (apres l'elimination des vides)
c
c      print*,'nouveau sauvetage de bd'
      write(etiq,*)
     + '''-- TYPE  N       BD(1) BD(2) BD(3) BD(4) BD(5) NBNODE RAISON'
     + //' NUREFG NUREFD NUREF1G NUREF1D NUREF2G NUREF2D'''
      depl=0
      mxchai=0
      do 1 i=1,ptbd
        nrfg =nuref(gauche,i)
        nrf1g=nuref1(gauche,i)
        nrf2g=nuref2(gauche,i)
        nrfd =nuref(droit,i)
        nrf1d=nuref1(droit,i)
        nrf2d=nuref2(droit,i)
        if(bd(0,i).eq.point)then
          work(i)=i-depl
          type='''POINT'''
        elseif(bd(0,i).gt.point)then
          work(i)=i-depl
          type='''CERCLE'''
        elseif(bd(0,i).eq.droite)then
          work(i)=i-depl
          type='''DROITE'''
        elseif(bd(0,i).eq.segmen)then
          work(i)=i-depl
          type='''SEGMENT'''
        elseif(bd(0,i).eq.arc)then
          work(i)=i-depl
          type='''ARC'''
        else
          depl=depl+1
          work(i)=-1
        endif
        mxchai=max(mxchai,work(i))
        if(work(i).ne.-1)then
          write(etiq,*)type,work(i)
     +      ,bd(0,i),bd(1,i),bd(2,i),bd(3,i),bd(4,i),bd(5,i)
     +      ,nbnode(i),raison(i),nrfg,nrfd,nrf1g,nrf1d,nrf2g,nrf2d
     +      ,fissur(i)
        endif
1      continue
 
c      sauvetage des splines en dernier pour etre sur que touts les poin
c      on deja ete crees
       do 2 i=1,ptbd
        if(bd(0,i).eq.spline)then
          mxchai=mxchai+1
          work(i)=mxchai
          type='''SPLINE'''
          nrfg =nuref(gauche,i)
          nrf1g=nuref1(gauche,i)
          nrf2g=nuref2(gauche,i)
          nrfd =nuref(droit,i)
          nrf1d=nuref1(droit,i)
          nrf2d=nuref2(droit,i)
c          endif
          bd(1,i)=length(int(bd(2,i)))
          write(etiq,*)type,work(i)
     +       ,bd(0,i),bd(1,i),bd(2,i),bd(3,i),bd(4,i),bd(5,i)
     +       ,nbnode(i),raison(i),nrfg,nrfd,nrf1g,nrf1d,nrf2g,nrf2d
     +      ,fissur(i)
c         sauvetage des adresses des points
          pt1=bd(2,i)
100       continue
          if(pt1.ne.nil)then
            write(etiq,*) work(car(pt1))
            pt1=cdr(pt1)
            goto 100
          endif
        endif
2      continue
 
c      pour appli2 et appli3 on sauve les domaines
       if(appli.eq.apli2.or.appli.eq.apli3)then
 
c        sauvetage des domaines
c           'domaine' bidon nbcomp nbint  nusd
c              *(nuelm ( 'droite' | 'gauche'))  (1 ... nbcomp)
c              *(nuelm   'interieur'        )  (1 ... nbint )
         ptdomn=sdomn
20       continue
         if(ptdomn.ne.nil)then
c          nombre de composantes de ce domaine
           nbcomp=0
c          parcourt des composantes et des elements interieurs du domain
c                                      (ptdomn)
           pt1=cdar(ptdomn)
21         continue
           if(pt1.ne.nil)then
             if(car(pt1).ne.nil)then
               nbcomp=nbcomp+1
             endif
c            composante suivante
             pt1=cdr(pt1)
             goto 21
           endif
c          nombre d'elements interieurs a ce domaine
           nbptin=0
           pt1=cdaar(ptdomn)
22         continue
           if(pt1.ne.nil)then
             nbptin=nbptin+1
c            point interieur suivant
             pt1=cdr(pt1)
             goto 22
           endif
c          on ecrit le nombre de composantes et le nombre d'elements int
c          le numero de domaine
           write(etiq,*)'''DOMAINE''',0
     +    ,float(nbcomp),float(nbptin),float(caaaar(ptdomn))
     +    ,0.,0.,0.,0,0.,0,0,0,0,0,0,.false.
c          re parcourt des composantes et des elements interieurs du dom
           pt1=cdar(ptdomn)
23         continue
           if(pt1.ne.nil)then
             if(car(pt1).ne.nil)then
c              on ecrit le numero du 1er element de la composante
c                       et (droit | gauche)
               if(cdaar(pt1).eq.gauche)then
                 write(etiq,*)work(caaar(pt1)),' ''GAUCHE'''
               else
                 write(etiq,*)work(caaar(pt1)),' ''DROITE'''
               endif
             endif
c            composante suivante dans le domaine
             pt1=cdr(pt1)
             goto 23
           endif
c          reparcourt des elements interieurs
           pt1=cdaar(ptdomn)
24         continue
           if(pt1.ne.nil)then
c            on ecrit l'adresse dans la bd des elements au deplacement p
c            du aux elements vides de la bd (work)
             write(etiq,*)work(car(pt1)),' ''INTERIEUR'''
c            element interieur suivant
             pt1=cdr(pt1)
             goto 24
           endif
c          triangle ou quadrangle
           pt1=cdaaar(ptdomn)
           if(car(pt1).eq.triang)then
             write(etiq,*)'''TRIANGLE''',0,float(car(pt1)),float(nil)
     +       ,float(nil),float(nil),float(nil),0.,0,0.,0,0,0
     +       ,0,0,0,.false.
           elseif(car(pt1).eq.quadra)then
             write(etiq,*)'''QUADRANGLE''',0,float(car(pt1))
     +       ,float(work(cadr(pt1))),float(work(caddr(pt1)))
     +       ,float(cadddr(pt1)),float(car(cddddr(pt1))),0.,0,0.,0,0,0
     +       ,0,0,0,.false.
           elseif(car(pt1).eq.bande)then
             write(etiq,*)'''BANDE''',0,float(car(pt1))
     +       ,float(work(cadr(pt1))),float(work(caddr(pt1)))
     +       ,float(work(cadddr(pt1))),float(work(car(cddddr(pt1))))
     +       ,0.,0,0.,0,0,0,0,0,0,.false.
           endif
 
c          domaine suivant
           ptdomn=cdr(ptdomn)
           goto 20
         endif
       endif
 
c            etat du system
       write(etiq,*)'''MASQUE'''  ,0
     +     ,masque(1),masque(2),masque(3),masque(4),0.,0.,
     +     ' 0 0. 0 0 0  0 0 0 ',.false.
       write(etiq,*)'''RAYON'''   ,0,rayon,' 0. 0. 0. 0. 0. ',
     +     '0 0. 0 0 0  0 0 0 ',.false.
       write(etiq,*)'''ANGLE'''   ,0,angle,' 0. 0. 0. 0. 0. ',
     +     '0 0. 0 0 0  0 0 0 ',.false.
       write(etiq,*)'''DISTANCE''',0,distan,' 0. 0. 0. 0. 0. ',
     +     '0 0. 0 0 0  0 0 0 ',.false.
       write(etiq,*)'''RAPPORT''' ,0,raport,' 0. 0. 0. 0. 0. ',
     +     '0 0. 0 0 0  0 0 0 ',.false.
       write(etiq,*)'''NOMBRE'''  ,0,float(nombre),' 0. 0. 0. 0. 0. ',
     +     '0 0. 0 0 0  0 0 0 ',.false.
       write(etiq,*)'''ECHELLE''' ,0,echel,' 0. 0. 0. 0. 0. ',
     +     '0 0. 0 0 0  0 0 0 ',.false.
       write(etiq,*)'''NUREF'''   ,0,float(nureff),' 0. 0. 0. 0. 0. ',
     +     '0 0. 0 0 0  0 0 0 ',.false.
       write(etiq,*)'''NB_INTERVALS''',0,float(nbintr)
     +     ,' 0. 0. 0. 0. 0. ','0 0. 0 0 0  0 0 0 ',.false.
       write(etiq,*)'''RAISON'''  ,0,raisoo,' 0. 0. 0. 0. 0. ',
     +     '0 0. 0 0 0  0 0 0 ',.false.
       write(etiq,*)'''NUDSD'''   ,0,float(nudsd),' 0. 0. 0. 0. 0. ',
     +     '0 0. 0 0 0  0 0 0 ',.false.
       end
