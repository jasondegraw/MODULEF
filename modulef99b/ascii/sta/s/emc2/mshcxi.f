      subroutine mshcxi (c,nu,tri,nbs,tete,iop,err)
      integer nbs,c(2,nbs),nu(6,2*nbs-2),tri(nbs),tete,iop
      integer mshlcl,err
      integer i,j,s,t,pf,ppf,psf,npf,pp,ps,taf,iaf,free,ttaf
      parameter (pp=3,ps=4)
c     initialisation de la free liste dans nu
      do 10 i=1,nbs+nbs-2
       nu(1,i)=i+1
       do 10 j=2,6
        nu(j,i)=0
10    continue
      nu(1,nbs+nbs-2)=0
      free = 1
c     initialisation du premier triangle
      t=free
      free = nu(1,free)
c     initialisation de la liste frontiere
      tete=free
      pf  =free
      do 20 i=1,3
       nu(i  ,t) = tri(i)
       nu(3+i,t) = -pf
       ppf       = pf
       free      = nu(1,pf)
       pf        = free
       if(i.eq.3) pf=tete
       nu(1,ppf) = tri(i)
       nu(2,ppf) = i + 3 + (2**3) * t
       nu(ps,ppf) = pf
       nu(pp,pf ) = ppf
20    continue
      if(iop.ge.50) call mshdrw (c,nu,6,t,iop)
c      print *,' free =',free,' nu ='
c      print '(6(i12))',((nu(i,j),i=1,6).j=1,4)
      do 30 i=4,nbs
       s=tri(i)
c       print *,' on attaque le sommet ',s
c       print *,'++++++++++++++++++++++++++++++'
       pf=mshlcl(c,nu,tete,s,nbs)
c      creation d'un nouveau triangle et modification de la frontiere
c      --------------------------------------------------------------
       t=free
       free = nu(1,free)
       npf  = free
       free = nu(1,free)
       psf  = nu(ps,pf)
       ttaf  = nu(2,pf)
       taf  = ttaf / (2**3)
       iaf  = ttaf - (2**3) * taf
c
c                  npf
c               1  x s               ---
c                 / \                ---
c              4 /   \ 6        ---  vide ---
c               /  t  \              ---
c            2 /   5   \ 3           ---
c------ --<---x---------x---------x- frontiere--<---
c          psf \  iaf  /  pf         ---
c               \ taf /         --- omega ---
c                \   /               ---
c                 \ /                ---
c                  x                 ---
c                                    ---
c     generation  de l'element t
       nu(1,t) = s
       nu(2,t) = nu(1,psf)
       nu(3,t) = nu(1,pf )
       nu(4,t) = -npf
       nu(5,t) = (2**3) * taf + iaf
       nu(6,t) = -pf
       nu(iaf,taf) = (2**3) * t + 5
c      update de la liste frontiere
       nu(ps,npf) = psf
       nu(ps,pf ) = npf
       nu(pp,npf) = pf
       nu(pp,psf) = npf
       nu(1,npf)  = s
       nu(2,npf)  = (2**3) * t + 4
       nu(2,pf )  = (2**3) * t + 6
       if(iop.ge.50) call mshdrw (c,nu,6,t,iop)
       call mshopt (c,nu,t,5,nbs,iop,err)
       if(err.ne.0) return
       call mshcvx (.true. ,c,nu,npf,nbs,iop,err)
       if(err.ne.0) return
       call mshcvx (.false.,c,nu,npf,nbs,iop,err)
       if(err.ne.0) return
30    continue
      end
