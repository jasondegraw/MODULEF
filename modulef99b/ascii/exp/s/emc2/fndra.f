      integer function fndra(adr1,adr2)
      integer adr1,adr2
c
c     elle fond les 2 arcs adr1 et adr2
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
       real xxx1,xxx2,yyy1,yyy2,d1a,d1b,d2a,d2b
       real xx1,yy1,xx2,yy2,dist,r1,r2
       integer i,j,nurfg,nurfd
 
c        testes preliminaires
c        ont ils le meme centre?
         dist=(bd(1,adr1)-bd(1,adr2))**2+(bd(2,adr1)-bd(2,adr2))**2
         dist=sqrt(dist)
         if( dist.gt.eps)then
           call scrtch(   'ERREUR: Arcs n''ayant pas le meme CENTRE'
     +                 // ', ne peuvent etre fondus')
           print*,'DIST=',dist
           fndra=nil
           return
         else
c          ont ils le meme rayon?
           r1=(bd(1,adr1)-bd(3,adr1))**2+(bd(2,adr1)-bd(4,adr1))**2
           r2=(bd(1,adr2)-bd(3,adr2))**2+(bd(2,adr2)-bd(4,adr2))**2
           r1=sqrt(r1)
           r2=sqrt(r2)
           if(abs(r1-r2).gt.eps) then
           call scrtch(   'ERREUR: Arcs n''ayant pas le meme RAYON'
     +                 // ', ne peuvent etre fondus')
           print*,'R1=',r1,' R2=',r2,' |R1-R2| =',abs(r1-r2)
           fndra=nil
           return
           endif
         endif
c        extremitees des 2 arcs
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
c     +         ,' de l''arc 1 et  l''extremitee',j,' de l''arc 2'
c        a une distance dist
         dist=min(d1a,d1b,d2a,d2b)
c        sont ils adjacents?
         if(sqrt(dist).gt.eps)then
c          arcs non adjacents
           call scrtch('ERREUR: Arcs NON ADJACENTS ne peuvent etre'
     +             //  ' fondus')
           fndra=nil
         else
           call drawad(adr1,-1)
           call drawad(adr2,-1)
c          libere arc 2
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
c          change arc 1
           if(i.eq.1)then
             bd(3,adr1)=xxx1
             bd(4,adr1)=yyy1
             nuref2(gauche,adr1)=nurfg
             nuref2(droit,adr1) =nurfd
           else
             nuref1(gauche,adr1)=nurfg
             nuref1(droit,adr1) =nurfd
           endif
           bd(5,adr1)=bd(5,adr1)+sign(bd(5,adr2),bd(5,adr1))
c          on aditionne le nombre de points intermediaires
           nbnode(adr1)=nbnode(adr1)+nbnode(adr2)
           fndra=adr1
         endif
      return
      end
