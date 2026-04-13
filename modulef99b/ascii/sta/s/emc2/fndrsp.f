      integer function fndrsp(adr1,adr2)
      integer adr1,adr2
 
c
c     elle fond les 2 splines adr1 et adr2 dans adr1
c        modifie la spline adr1, mais pas celle adr2
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
       real xxx1,xxx2,yyy1,yyy2,d1a,d1b,d2a,d2b
       real xx1,yy1,xx2,yy2,dist
       integer i,j,pt1,pt2
 
c        extremitees des 2 splines
         call extrm2(adr1,xx1,yy1,xx2,yy2)
         call extrm2(adr2,xxx1,yyy1,xxx2,yyy2)
c        quelle sont leurs extremitees communes
         d1a=(xx1-xxx1)**2+(yy1-yyy1)**2
         d1b=(xx1-xxx2)**2+(yy1-yyy2)**2
         d2a=(xx2-xxx1)**2+(yy2-yyy1)**2
         d2b=(xx2-xxx2)**2+(yy2-yyy2)**2
         dist=min(d1a,d1b,d2a,d2b)
         if    (d1a.eq.dist)then
           i=1
           j=1
         elseif(d2a.eq.dist)then
           i=2
           j=1
         elseif(d1b.eq.dist)then
           i=1
           j=2
         elseif(d2b.eq.dist)then
           i=2
           j=2
         endif
c         print*,'l''extremitee commune est l''extremitee',i
c     +         ,' de la spline 1 et  l''extremitee',j,' de la spline 2'
c        a une distance dist
         if(dist.gt.100.*eps)then
c          splines non adjacents
           call scrtch('ERREUR: Splines non adjacentes ne peuvent etre'
     +             //  ' fondues')
           fndrsp=nil
         else
           call drawad(adr1,-1)
           call drawad(adr2,-1)
           pt1=bd(2,adr1)
           pt2=bd(2,adr2)
c          libere spline 2
           bd(0,adr2)=vide
c          change spline 1
           if(i.eq.1)then
c            on enleve le point 1 de 1 car il est commun
             if(j.eq.1)then
               bd(2,adr1)=appenx(nrever(pt2),cdr(pt1))
               nuref1(gauche,adr1)=nuref2(droit ,adr2)
               nuref1(droit ,adr1)=nuref2(gauche,adr2)
             else
               bd(2,adr1)=appenx(pt2,cdr(pt1))
               nuref1(gauche,adr1)=nuref1(gauche,adr2)
               nuref1(droit ,adr1)=nuref1(droit ,adr2)
             endif
           else
c            on enleve le point 1 de 2 car il est en double
             if(j.eq.1)then
               bd(2,adr1)=appenx(pt1,cdr(pt2))
               nuref2(gauche,adr1)=nuref2(gauche,adr2)
               nuref2(droit ,adr1)=nuref2(droit,adr2)
             else
               bd(2,adr1)=appenx(pt1,cdr(nrever(pt2)))
               nuref2(gauche,adr1)=nuref1(droit ,adr2)
               nuref2(droit ,adr1)=nuref1(gauche,adr2)
             endif
           endif
           bd(1,adr1)=length(pt1)
c          on aditionne le nombre de points intermediaires
           nbnode(adr1)=nbnode(adr1)+nbnode(adr2)
           fndrsp=adr1
         endif
      end
