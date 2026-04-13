      subroutine compss(n,c1,n1,p1,lst,eps,hcd,nbhcd,nbpoc)
c  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c  but : retrouver les point egaux des 2 ensembles de points
c  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c  parametres :
c  ----------
c  entree :
c       n             dimension de l'espace 1 ,2, ou 3
c       c1(1:n,1:n1)  tableau des coordonnees des points de l'ensemble 1
c       n1            nb de points de l'ensemble 1
c       eps           epsilon relatif definisant l'egalite de 2 points
c       nbhcd         taille de la table de hcode (generalement 1024)
c       hcd(0:nbhcd-1)tableau de travail
c       p1(1:n1)      tableau de travail
c sortie :
c       nbpoc       nombre de point commun
c
c     restriction : il faut que les points de l'ensemble 1 soit separes
c     d'au moins 2*epsr pour que le resultat soit coherant ( sinon un
c     point de 2 pourait etre egal a 2 points de 1).
c  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c  programmeur :  f.hecht inria  mai 1986
c  ...................................................................
      integer n,n1,nbhcd,nbpoc
      integer p1(n1),lst(n1),p,rcpnt1,hcd(0:nbhcd-1),cas(8)
      real c1(n,n1)
      real x(2,3),eps,epsr,coef,meps
      integer i,j,k,l,nbcas,imprim

  200 format(' %% erreur rcpnts : dimension de l''espace <1 ou >3 ')

      imprim = 6
c     --- calcule les extremums des points
      nbpoc = 0
      do 30 i=1,n1
       lst(i)=i
   30 continue
      if(n.gt.3.or.n.lt.1) then
        write (imprim,200) n
        return
      endif
      do 10 j=1,n
         x(1,j)=c1(j,1)
         x(2,j)=c1(j,1)
   10 continue
      do 20 i=2,n1
         do 20 j=1,n
            x(1,j)=min(x(1,j),c1(j,i))
            x(2,j)=max(x(2,j),c1(j,i))
   20 continue
      epsr = 1.e-20
      do 35 i=1,n
         epsr = max(epsr,x(2,i)-x(1,i))
   35 continue
      meps=1./(2**10)
      coef = 1./(epsr*max(2.*eps,meps))
      epsr = epsr*eps
      print *,'eps=',eps,' epsr=',epsr,' coef=',coef
      do 40 i=0,nbhcd - 1
         hcd(i)=0
   40 continue
      do 100 i=1,n1
         call rcpnt2(n,x,c1,i,cas,nbcas,coef)
         do 90 k=1,nbcas
            p=hcd(mod(cas(k),nbhcd))
   70       continue
            if(p.ne.0) then
              do 80 l=1,n
                if(abs(c1(l,p)-c1(l,i)).le.epsr) goto 80
                p = p1(p)
                goto 70
   80         continue
c             les point p est i sont egaux (par construction p =< i)
cx              print *, ' p = i',i,p
cx     +           ,' xyz(i)=',(c1(l,i),l=1,n),' xyz(p)=',(c1(l,p),l=1,n)
              lst(i) = p
              nbpoc = nbpoc + 1
              goto 95
            endif
   90    continue
   95   continue
        k = mod(rcpnt1(n,x,c1,i,coef),nbhcd)
        p1(i)=hcd(k)
        hcd(k)=i
  100 continue
      do i=1,n1
        lst(i)=lst(lst(i))
      enddo
c     dans lst(i) = est le point de plus petit numero .eq. point i
      end
