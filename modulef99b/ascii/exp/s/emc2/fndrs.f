      integer function fndrs(adr1,adr2)
      integer adr1,adr2
c
c     elle fond les 2 segments adr1 et adr2
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
       real xxx1,xxx2,yyy1,yyy2,d1a,d1b,d2a,d2b
       real xx1,yy1,xx2,yy2,dist
       integer i,j,nurfg,nurfd
 
c        extremitees des 2 segments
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
c     +         ,' du segment 1 et  l''extremitee',j,' du segment 2'
c        a une distance dist
         dist=min(d1a,d1b,d2a,d2b)
         if(sqrt(dist).gt.eps)then
c          segments non adjacents
           call scrtch('ERREUR: Segments non adjacents ne peuvent etre'
     +             //  ' fondus')
           fndrs=nil
         else
           call drawad(adr1,-1)
           call drawad(adr2,-1)
c          libere segment 2
           bd(0,adr2)=vide
           if(j.eq.1)then
             xxx1=xxx2
             yyy1=yyy2
             nurfg=nuref2(gauche,adr2)
             nurfd=nuref2(gauche,adr2)
           else
             nurfg=nuref1(gauche,adr2)
             nurfd=nuref1(gauche,adr2)
           endif
c          change segment 1
           if(i.eq.1)then
             bd(1,adr1)=xxx1
             bd(2,adr1)=yyy1
             nuref2(gauche,adr1)=nurfg
             nuref2(droit,adr1)=nurfd
           else
             bd(3,adr1)=xxx1
             bd(4,adr1)=yyy1
             nuref1(gauche,adr1)=nurfg
             nuref1(droit,adr1)=nurfd
           endif
c          on aditionne le nombre de points intermediaires
           nbnode(adr1)=nbnode(adr1)+nbnode(adr2)
           fndrs=adr1
         endif
      return
      end
