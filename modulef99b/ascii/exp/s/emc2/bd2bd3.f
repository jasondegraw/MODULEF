      subroutine bd2bd3 (err)
        integer err
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'

c
c
c     elle converti la bd appli2 en bd pour appli3
c      - fait la separation des extremitees des fissures,
c      - chaine circulairement par adp1 les points ainsi separes,
c      - met l'adresse du point extremite d'un element dans nuref1 et nu
c      - met le numero de ref de l'extremite dans le nurefg du point,
c      - cree aux points les adjabd correctement)
c      - garde dans adp2 du point la liste des adjacents en bd appli2
c                                   (pour bd3bd2)
c
      real verifc
      external verifc
      double precision dinfo,cpu
      character  txt*80,buf*256
      integer impres
      integer i,j,k,refpts,xc,yc
      real    dx,dy,dalpha,abscis
      integer ptdomn,pt1,ptcomp,nbsdq
      logical regul
 
      integer nbs1
      real coef,puis,surfac
      integer nuu(3,2*nbtmxx)
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
       integer intg,type,contrs,mini,maxi
       real reel,minr,maxr
       logical bool
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
      equivalence (nuu,nsea)

      err =0
      if(typebd.eq.apli3)then
        call scrtch('bd2bd3:on est deja dans le type mesh de bd')
        print*,'bd2bd3:on est deja dans le type mesh de bd'
        goto 99999
      endif
c      print *,'#####################################################'
c      call dumpbd
c      print *,'#####################################################'
      finbd3 = finbd
      nbt=0
      nbs=0
      nba=0
      nbsd=0
      nbtria = 0
      nbquad = 0
      coef=.7165
      puis=.25
c   on construit les sommets et les aretes des contours de la bd
c------------------------------------------------------------------

      refpts = 0
      xc = mxbd
      yc = mxbd + mxnode
      do 10 i=1,mxbd
        work(refpts+i)=0
10    continue
 
c     remarque:
c     work(refpts+i) => donnera le numero du point i de la bd dans
c           le maillage  si work(refpts+i) <>0
c           sinon le point ne pas encore une point du maillage
c
      do 50 i=1,ptbd
        nbnode(i)=max(nbnode(i),2)
        if(raison(i).le.0.)then
          raison(i)=1.
        endif
        if(    bd(0,i).eq.arc
     +     .or.bd(0,i).eq.spline
     +     .or.bd(0,i).eq.segmen)
     +  then
c         generation des points intermediaires
          call gnin(bd(0,i),xwork(xc+1),xwork(yc+1),nbnode(i),raison(i))
          if(raison(i).eq.1.)then
            dalpha=1./(nbnode(i)-1)
          else
            dalpha=(raison(i)-1.)/((raison(i)**(nbnode(i)-1))-1.)
          endif
          j = adp1(i)
          if(work(refpts+j).eq.0) then
c           on construit le point extremite 1  si il n'existe pas
            nbs=nbs+1
            if(nbs.gt.nbpmx) goto 33333
            cr(1,nbs)=bd(1,j)
            cr(2,nbs)=bd(2,j)
            refs(nbs)=j
            work(refpts+j)=nbs
            abcurv(nbs)=0.
          endif
          abscis = 0.
          nba = nba + 1
          work(refpts+i) = nba
          aretbd(1,nba) = work(refpts+j)
          refa(nba)  = i
          do 30 j=1,nbnode(i)-2
            abscis = abscis + dalpha
            nbs=nbs+1
            if(nbs.gt.nbpmx) goto 33333
            cr(1,nbs)=xwork(xc+j)
            cr(2,nbs)=xwork(yc+j)
            refs(nbs)=i
            abcurv(nbs)=abscis
            dalpha = dalpha * raison(i)
            aretbd(2,nba) = nbs
            nba = nba + 1
            refa(nba)  = i
            aretbd(1,nba)=nbs
30        continue
          j = adp2(i)
          if(work(refpts+j).eq.0) then
c           on construit le point extremite 2 si il n'existe pas
            nbs=nbs+1
            if(nbs.gt.nbpmx) goto 33333
            cr(1,nbs)=bd(1,j)
            cr(2,nbs)=bd(2,j)
            refs(nbs)=j
            work(refpts+j)=nbs
            abcurv(nbs)=0.
          endif
          aretbd(2,nba) = work(refpts+j)
        endif
50    continue
      if(nba.eq.0.and.nbs.eq.0) then
        goto 99999
      endif
      nbs1=nbs
 
c-----------------------------------------------------------
c     generation de la demande de triangulation du sous_domaine
c-----------------------------------------------------------
 
      ptdomn=sdomn
c     parcourt des sous domaines (ptdomn)
      nbsd=0
      nbsdq = 0
60    continue
      if(ptdomn.ne.nil)then
        pt1=cdar(ptdomn)
        if(pt1.ne.nil)then
c         verification de la composante et chainage dans link des elemen
c                      de la composante
          ptcomp = car(pt1)
          surfac=verifc(ptcomp)
          i=caar(ptcomp)
          if(car(cdaaar(ptdomn)).ne.triang)then
c           decoupe en quadrangles
            nbsdq = nbsdq + 1
          elseif(nbsd.lt.nbsdmx) then
            nbsd=nbsd+1
            sd(2,nbsd)  = nbsd
            refsd(nbsd) = caaaar(ptdomn)
            if(cdar(ptcomp).eq.droit) then
              sd(1,nbsd) = - work(refpts+i)
            else
              sd(1,nbsd) =   work(refpts+i)
            endif
          else
            call scrtch('Il y a plus de 1024 sous domaines')
          endif
        endif
c       sous domaine suivant
        ptdomn=cdr(ptdomn)
        goto 60
      endif
c
      if(nbsd+nbsdq.eq.0) then
       ptcomp = comp
70     continue
       if(ptcomp.ne.nil) then
         if(verifc(ptcomp).gt.0.) then
          i=caar(ptcomp)
          if(nbsd.lt.nbsdmx) then
            nbsd=nbsd+1
            sd(2,nbsd)  = nbsd
            refsd(nbsd) = 0
            if(cdar(ptcomp).eq.droit) then
              sd(1,nbsd) = - work(refpts+i)
            else
              sd(1,nbsd) =   work(refpts+i)
            endif
          else
            call scrtch('Il y a plus de 1024 sous domaines')
          endif
         endif
         ptcomp=cdr(ptcomp)
         goto 70
       endif
      endif
      if(nba.eq.0.or.nbs.eq.0.or.nbsd+nbsdq.eq.0)then
        call scrtch('Il n''y a rien a generer pour MSHPTG')
        err = 100
        return
      endif
      if(nbsd.ne.0) then
        impres=1
c       pas de contraintes pour innum
        contrs=0
c       entree d'un entier
        type=0
        call innum('Entrez le parametre d''impression'
     +         // ' ( (cr) => standart, autre=debug'
     +      ,reel,impres,bool,type,contrs,mini,maxi,minr,maxr)
 
c       pas de contraintes pour innum
        contrs=0
c       entree d'un real
        type=1
      call innum('Entrez le coef ((cr) =>.7165, si > maillage plus fin)'
     +      ,coef,intg,bool,type,contrs,mini,maxi,minr,maxr)
 
c       pas de contraintes pour innum
        contrs=0
c       entree d'un real
        type=1
        call innum('Entrer la Puis ( (cr) =>.25 '
     +    //  'si > diminue la propagation des raffinements)'
     +      ,puis,intg,bool,type,contrs,mini,maxi,minr,maxr)
 
        print*,'BD2BD3: avant l''appel a mshptg:',
     +      'impres=',impres,', coef=',coef,', puis=',puis,
     +      ', nbt=',nbt,', nbs=',nbs,', nba=',nba,', nbsd=',nbsd
        if(mod(impres,10).gt.7)then
          write(*,9999)(i,aretbd(1,i),i,aretbd(2,i),i=1,nba)
9999      format('aretbd(1,',i3,')=',i4,'   aretbd(2,',i3,')=',i4)
          write(*,9998)(i,cr(1,i),i,cr(2,i),i=1,nbs)
9998      format('cr(1,',i3,')=',g13.5,'   cr(2,',i3,')=',g13.5)
          write(*,9997)(i,sd(1,i),i,sd(2,i),i=1,nbsd)
9997      format('sd(1,',i3,')=',i4,'   sd(2,',i3,')=',i4)
        endif
 
        call noirci(fentre)
        call ligh3(-1,-1,colofe)
        call thick(epais)
        call limits(0)
        call thick(mince)
        do 80 i=1,nbs
          work(nbpmx+i)=0
          xwork(i)=0.
80      continue
        dy = infini
        do 90 i=1,nba
          j=aretbd(1,i)
          k=aretbd(2,i)
          dx = sqrt( (cr(1,j)-cr(1,k))**2 + (cr(2,j)-cr(2,k))**2)
          call mov2to(cr(1,j),cr(2,j))
          call lin2to(cr(1,k),cr(2,k))
          work(nbpmx+j)=work(nbpmx+j)+1
          xwork(j)  = xwork(j)+dx
          work(nbpmx+k)=work(nbpmx+k)+1
          xwork(k)  = xwork(k)+dx
          dy=min(dx,dy)
90      continue
        do 100 i=1,nbs
          if(work(nbpmx+i).ne.0) then
            xwork(i)=xwork(i)/work(nbpmx+i)
          else
            xwork(i)=dy
          endif
100     continue
         call intext('Tapez return pour regulariser sinon'              #FR
     +            //' pas de regularisation',80,txt,i)                  #FR
C        call intext('Enter return for regularization otherwise'        #GB
C    +            //' non regularization',80,txt,i)                     #GB
        regul = i.eq.0
        if(regul) then
          call scrtch('On attend un peu s.v.p et on regularise')        #FR
C         call scrtch('We wait until meshing and regularizing')         #GB
        else
          call scrtch('On attend un peu s.v.p et on ne regularise pas') #FR
C         call scrtch('We wait until meshing ')                         #GB
        endif
        call noirci(fentre)
        call ligh3(-1,-1,colofe)
        call thick(epais)
        call limits(0)
        call thick(mince)
        cpu0 = dinfo('CPU')
        call mshptg(cr,xwork,work(nbpmx+1),nuu,nbs,nbpmx,work(3*nbpmx+1)
     +           ,aretbd,nba,sd,nbsd,reft
     +           ,nbt,coef,puis,impres,regul,err)
        print *,'temps cpu de maillage =',dinfo('CPU')-cpu0,' s'
        if(err.eq.0) then
c         on boucle de nbt a 1 car nsea et nuu sont equivalences
          do 102 i=nbt,1,-1
            apavue(i)=0
          do 102 j=1,3
            nsea(j,i)=nuu(j,i)
            nsea(j+3,i)=0
102       continue
        endif
        call fentr2(fentre(1),fentre(2),fentre(3),fentre(4))
        call masqu2(masque(1),masque(2),masque(3),masque(4))
        print*,'BD2BD3: apres l''appel a mshptg:',
     +      'impres=',impres,', coef=',coef,', puis=',puis,
     +      ', nbt=',nbt,', nbs=',nbs,', nba=',nba,', nbsd=',nbsd
      endif ! fin de   if(nbsd.ne.0)
      if (err.eq.0.and.nbsdq.ne.0) then
        ptdomn=sdomn
        print *,'-- parcourt des sous domaines (ptdomn) a quadranguler'
105     continue
        if(ptdomn.ne.nil)then
          pt1=cdar(ptdomn)
          if(pt1.ne.nil)then
c           verification de la composante et chainage dans link des elem
c                        de la composante
            ptcomp = car(pt1)
            surfac=verifc(ptcomp)
            i=caar(ptcomp)
            if(car(cdaaar(ptdomn)).ne.triang)then
c             decoupe en quadrangles
              if(nbsd.lt.nbsdmx) then
                nbsd=nbsd+1
                sd(2,nbsd)  = nbsd
                refsd(nbsd) = caaaar(ptdomn)
                if(cdar(ptcomp).eq.droit) then
                  sd(1,nbsd) = - work(refpts+i)
                else
                  sd(1,nbsd) =   work(refpts+i)
                endif
                call gmshq(mxbd+2*mxnode,ptdomn,nbsd,err)
              else
                call scrtch('Il y a plus de 1024 sous domaines')
              endif
            endif
          endif
c         sous domaine suivant
          ptdomn=cdr(ptdomn)
          goto 105
        endif
      endif
      if(nbt.eq.0.or.err.ne.0) then
        nbt = 0
        nbs = 0
        nba = 0
        nbsd = 0
        err = 200
        return
      endif
      do 110 j=nbs1+1,nbs
        abcurv(j) = 0.
        refs(j)=0
110   continue
      do 160 i=1,nbsd
       ptorsd(i)=i
       tetsd(i)=finsd
       strfsd(i)=1
       do 150 k=1,3
        do 150 j=1,3
          if(j.eq.k) then
            trfsd(j,k,i) = 1.0
          else
            trfsd(j,k,i) = 0.0
          endif
150    continue
160   continue
      do 170 i=1,nbs
       nsorig(i)=i
170   continue
      call chtrgl
      call genadj(work,xwork,work(2*nbpmx+1),nbpmx+nbtmx)
      call chtrgl
      call mshfss (-1)
c------------------- fin ---------------------------------
99999 continue
c     --------
2299  format('nb de sommets =',i6,'; nb de triangles =',i6
     +                            ,'; nb de quadrangles =',i6
     +        ,'; nb de sous domaines =',i4,'; nb d''aretes =',i5)
      write (buf,2299) nbsrft,nbtria,nbquad,nbsd,nba
      call scrtch(buf)
      typebd=apli3
      finbd3=finbd
c      print*,'bd2bd3: ptbd=',ptbd,' finbd=',finbd,' finbd3=',finbd3
      err = 0
      return
33333 continue
      err = 300
      call scrtch('ERREUR bd2bd3: trop de point genere sur le ligne')
      end
