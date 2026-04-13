       subroutine gibbsa (n,ptvois,vois,r,m,nv,nx,ny,nn,w1,w2
     +                  ,pfold,pfnew,impre,nfout)
c-----------------------------------------------------------------------
c  but: calculer une renumerotation des sommets d'un graphe defini par:
c     par la methode de gibbs
c-----------------------------------------------------------------------
c  entree
c --------
c     n = nb de sommet du graphe
c      les voisins d'un sommet i ont pour numero :
c     ( vois(j) , j=ptvois(i),ptvois(i+1)-1 )
c
c     impre   parametre d'impression
c     nfout   numero du fichier pour impression
c
c  sortie
c  ------
c     r(1:n) tableau donnant la nouvelle numerotation:
c       r(i) = nouveau numero du sommet i
c     pfolf = ancien  profile
c     pfnew = nouveau profile
c
c  tableau de travail :
c  --------------------
c     m(n)
c     nv(0:n+n)
c     nx(n)
c     ny(n)
c     nn(0:n)
c     w1(n)
c     w2(n)
c
c-----------------------------------------------------------------------
c     programmeur f. hecht inria le 3/02/1987
c-----------------------------------------------------------------------
 
      integer n,ptvois(1:n+1),vois(*),r(n),m(n),nv(0:n+n),pfold,pfnew,
     +        nfout,impre,nx(n),ny(n),nn(0:n),w1(n),w2(n)
      integer i,j,k,p,niveau,bold,bnew,
     +        new,old,nbcc,x,y,p1,p2,degre,degi,nbpass,
     +        new1,opt,option,pf,pf1,devic
 
c
c     tri des voisins d'un sommet du graphe par degre croissant
c---------------------------------------------------------------
      p2 = ptvois(1)-1
      do 10 i=1,n
       p1 = p2 + 1
       p2 = ptvois(i+1)-1
       call gibbs1(p2-p1+1,vois(p1),ptvois)
       if(impre.le.-9) then
        write (nfout,*) 'les voisin de ',i,'sont: ', (vois(j),j=p1,p2)
       endif
10    continue
      do 20 i=1,n
       r(i) = 0
20    continue
c     boucle sur les composante connexe du graphe
      new = 0
      nbcc = 0
30    continue
      if(new.lt.n) then
        nbcc = nbcc + 1
c       recherche d'une racine y (un sommet non numerote) de degree mini
        y = 0
        degre = n + 1
        do 40 i=1,n
          if(r(i).le.0) then
            degi=ptvois(i+1)-ptvois(i)
            if(degi.lt.degre) then
              degre = degi
              y = i
            endif
          endif
40      continue
        if (y.eq.0)then
           call enddev(devic)
           stop 'fatale ERREUR  gibbs 2 : pb racine'
        endif
        call gibbsd(y,n,ptvois,vois,nv,r,niveau)
        nbpass = 0
 
50      continue
          nbpass = nbpass + 1
          x = y
          p = niveau
          k = 0
          do 60 i=nv(p)+1,nv(p+1)
           k = k + 1
           m(k)=nv(i)
60        continue
          call gibbs1(k,m,ptvois)
          do 70 i=1,k
            y = m(i)
            call gibbsd(y,n,ptvois,vois,nv,r,niveau)
            if(niveau.gt.p) goto 50
70        continue
        y = m(1)
        if(impre.lt.0) then
          write(nfout,*)
     +  '    nb de pass pour trouver le pseudo diametre',nbpass
     +         ,' x=',x,',y=',y,' de la composante connexe ',nbcc
          write (nfout,*) ('-',i=1,78)
        endif
c       optimisation de la descendance de la numerotation
c       -------------------------------------------------
        call gibbsb(x,y,n,ptvois,vois,nx,ny,nv,nn,m,w1,w2,r,impre,nfout)
c
c     renumerotation de cuthill mac kee avec la meilleur des 4 options
c     -----------------------------------------------------------------
        pf = 2**30
        option = -2
        new1 = new
        do 80 opt = -2,2
          new = new1
          if(opt.ne.0) then
            call gibbst (n,p,nv,nn,ptvois,vois,m,r,new,opt,pf1,
     +                  impre,nfout)
            if(pf1.lt.pf) then
              pf = pf1
              option = opt
            endif
          endif
80      continue
        if(impre.ne.0) write (nfout,*) '    on a choisi l''option ',
     +             option,', new =',new
        new = new1
        call gibbst (n,p,nv,nn,ptvois,vois,m,r,new,option,pf1,
     +               impre,nfout)
        goto 30
      endif
      if(impre.ne.0) write(nfout,*)
     +       '   nb de composante connexe du graphe =',nbcc
c     calcul du profile
      pfold = 0
      pfnew = 0
      bnew = 0
      bold = 0
      do 110 i=1,n
       old = i
       new = r(i)
       do 100 j=ptvois(i),ptvois(i+1)-1
        old= min( old ,   vois(j)  )
        new= min( new , r(vois(j)) )
100    continue
       pfold = pfold + i-old+1
       bold  = max(bold,i-old+1)
       pfnew = pfnew + r(i)-new+1
       bnew = max(bnew,r(i)-new+1)
110   continue
      if(impre.ne.0) then
        write(nfout,*)'profile  old  = ',pfold,', profile  new = ',pfnew
        write(nfout,*)'1/2 bande old = ',bold ,', 1/2 band new = ',bnew
      endif
      end
