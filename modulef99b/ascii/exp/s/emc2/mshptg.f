      subroutine mshptg(cr,h,c,nu,nbs,nbsmx,tri,arete,nba,sd,nbsd,reft
     +                 ,nbt,coef,puis,iop,regul,err)
c-----------------------------------------------------------------------
c      but:  construire une triangulation a partir d'un ensemble de
c             points et d'un maillage frontalier
c-----------------------------------------------------------------------
c     entre :
c     -------
c           cr(2,nbsmx)  tableau des coordonnees des nbs points donnes
c
c           h (nbsmx)    tableau du h local voulu autour de chaque point
c                          donnes
c
c           nbs          nombre de points donnes
c           nbsmx        nombre de points maximal a cree
c                        si nbs  = nbsmx ont ne cree pas de points
c                        si nbs  < nbsmx => erreur
c
c           arete(2,nba) tableau des aretes du maillage a forcer
c                          exemple :la frontiere
c
c           nba          le nombre d'aretes du maillage
c
c           sd(2,nbsd)   tableau definisant les nbsd  sous domaine
c                          (reference des triangles gerener)
c                          abs(sd(1,i)) =  numero d'une l'arete
c                          si sd(1,i) est positive alors le sous domaine
c                          est a gauche de l'arete sinon il est a droite
c                          sd(2,i) donne le numero du sous doimaine
c
c           iop          option de trace et d'impression
c                        1) impre = mod(iop,10)
c                           impre = 0 => pas impression
c                           impre > 4 => le resultat est imprime
c                           impre > 5 => debug
c                        2) iop  <10 ==> pas de graphique
c                            iop > 9  on trace le  mailage construit
c                            iop > 29  + numero des points
c                            iop > 49  on  trace  tout les mouvement
c                                      des triangles
c                            iop > 99  un (cr) est attendu apres tracer
c                                      de triangle
c                            le graphique utilise fortran-3d
c                            -------------------------------
c
c           puis         coefficent de generation des points
c                        .1  => on propage plus loin les raffinements
c                               donnes par h
c                        .25 => valeur conseillee
c
c           coef         coefficent sur le test arret
c                          le valeur conseillee est .75
c                          remarque le nombre de points generes est en
c                          o(coef**2)
c
c          regul        = .true. => regularisation
c          regul        = .false. => pas de regularisation
c
c        tableaux de travail:
c        --------------------
c
c           c(2,nbsmx)    tableau d'entiers (copie de coordonnees)
c           tri(ltri)     tableau d'entiers
c
c        out :
c        -----
c
c         nbs         nombre de points   donnes + generes
c         nbt         nombre de triangles generes
c         cr(1:2,nbs) coordonnees des sommets donnes + generes
c         nu(1:3,nbt) sommets des triangles (tableau des connections)
c                       telle que les sommets tourne dans le sens direct
c         reft(1:nbt) numero de sous domaine de chaque triangle
c
c         err    si err = 0 alors pas de probleme
c                sinon nbt = 0 et pas de triangulation
c
c     dimension des tableaux
c     ----------------------
c     definition des parameters
c     nbtmx = 2*(nbsmx-1) ,  ltri = max(4*nbsmx+2*nbsd,nba)
c
c     integer : nu(6*nbtmx) , reft(nbtmx) , c(2*nbsmx) , tri(ltri)
c     integer : arete(2,nba), sd(2,nbsd)
c     real    : cr(2*nbsmx) , h(nbsmx)
c
c----------------------------------------------------------------------
c     programmeur f.hecht, inria rocquencourt, 78153 le chesnay, france
c           version 1.0  mars 1986
c-----------------------------------------------------------------------
c    dcl
      integer nbs,nbt,nba,nbsmx,nbsd
      integer c(2,nbsmx),tri(*),arete(2,nba),sd(2,nbsd)
      integer nu(12*(nbsmx-1)),reft(2*(nbsmx-1))
      integer iop,err
      real cr(2,nbsmx),h(nbsmx),coef,puis
c...... dcl des variables locales ......................................
      integer i,j,k,t,tete,impre,nbtgrn,nbsgrn
      real trfri(4)
c...... dcl des parametres de la regularisations`
      logical regul
      integer itermx
      real omega,epss
      parameter (itermx=20,omega = 1.4,epss = .005)
c...... fin dens dcl....................................................
      include 'emc2_cr8.ins'
 
      impre=mod(iop,10)
      err = 0
      nbt = 0
      if(nbs.lt.3.or.nbsmx.lt.nbs) then
        err = 1
        print *,'fatal ERROR mshpts : le nombre de points ',nbs
     +         ,' est < 3 ou > ',nbsmx,' nb de maximal '
        return
      endif
c-------------------------
c preparation des donnees
c-------------------------
      call mshtri (cr,c,nbs,tri,tri(nbs+1),trfri,iop,err)
      if(err.ne.0) return
      if(iop.ge.50) call clnfnt
c--------------------------------
c maillage de l enveloppe convexe
c--------------------------------
      call mshcxi (c,nu,tri,nbs,tete,iop,err)
c-----------------------------------------------------------------------
c     definition de tableau nu(1:6,2*nbs-2)
c-----------------------------------------------------------------------
c     nu(*,ie) definit soit un element ,soit un sommet frontiere
c     si nu(5:6,ie) = (0,0) alors ie est un sommet frontiere
c     avec nu(1,ie) = numero du sommet
c          nu(2,ie) = 8*t + a
c                     ou t est le numero du triangle ayant l'arete
c                     frontiere (a) dont le premier sommet est nu(1,ie)
c          nu(3,ie) = pointeur dans nu sur sommet frontiere precedent
c          nu(4,ie) = pointeur dans nu sur sommet frontiere suivant
c
c     sinon ie est un element :
c          nu(1:3,ie) numero des 3 sommets du triangle ie tournant dans
c                     le sens direct
c          nu(4:6,ie) = (d4,d5,d6) donnee des 3 aretes ai
c           ai est forme des sommets nu(i-3,ie),nu(mod(i,3)+1,ie)
c           si di < 0 alors arete i est frontiere et -di est pointeur
c             sur 1er sommet frontiere de i
c           sinon arete est interne et di = 8*ta + ata
c              ou ta est le numero du triangle adjacent a l'arete
c              et ata est le numero de l'arete dans ta
c-----------------------------------------------------------------------
      if(err.ne.0) return
c
      do 10 i=1,nbs
        tri(i)=0
10    continue
      if(impre.gt.4)  print *,'frontiere convexe tete =',tete
      i=tete
20    continue
      if(impre.gt.4) then
        print *,i,' s = ',nu(6*(i-1)+1),' t = ',nu(6*(i-1)+2)/8
     +         ,' a= ',mod(6*(i-1)+2,8),' precedent =',nu(6*(i-1)+3)
      endif
      j=nu(6*(i-1)+4)
      tri(nu(6*(i-1)+1))=nu(6*(j-1)+1)
      i=j
      if(i.ne.tete) goto 20
c-----------------------------
c traitement frontiere
c-----------------------------
      if(impre.ge.4)  print *,' les elements '
      call mshfrt(c,nu,nbs,arete,nba,sd,nbsd,reft,tri,iop,err)
      if(err.ne.0) return
c-------------------------------------------------------------------
c       on a modifie nu les sommets frontiere n'ont plus de sens
c       ainsi que les pointeurs sur ces elements
c-------------------------------------------------------------------
      nbsgrn = nbs
      call mshgpt (c,cr,nu,h,reft,nbsgrn,nbsmx,nbtgrn,coef,puis,trfri
     +            ,iop,err)
      if(err.ne.0) return
      if(iop.ge.10)then
       call clnfnt
       call ligh3(-1,-1,pafond)
      endif
c     construction du tableau nu(1:3,1:nbt)
c------------------------------------------
      nbt=0
      k = 0
      j = 1
      do 200 t=1,nbtgrn
       if(nu(j+5).ne.0) then
         nbt=nbt + 1
         reft(nbt) = reft(t)
         do 190 i=0,2
          k=k+1
          nu(k)=nu(j+i)
190      continue
         if(iop.ge.10) call mshdrw (c,nu,3,nbt,iop)
         if(impre.gt.4) print '(7i12)',t,(nu(j+i),i=0,5)
       endif
       j = j + 6
200   continue
c     dans nu il y a (s1(t),s2(t),s3(t),t=1,nbt)
c     ou s1 s2 s3 sont les 3 sommets de t
c------------------------------------------------
      do 210 i =1,nbs
       tri(i)=1
210   continue
      do 220 i=nbs+1,nbsgrn
       tri(i)=0
220   continue
      if(regul) then
        call mshvoi (nu,tri(nbsgrn+1),nu(nbt*3+1),nbt,nbsgrn)
        call mshrgl (cr,tri,nbsgrn,nu,tri(nbsgrn+1),nu(nbt*3+1),nbt
     +              ,omega,itermx,epss,iop)
      endif
      nbs = nbsgrn
      end
