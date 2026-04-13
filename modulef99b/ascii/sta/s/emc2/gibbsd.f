      subroutine gibbsd(racine,n,ptvois,vois,nv,r,niveau)
c-----------------------------------------------------------------------
c     but construire la structure des descendant de racine  du graphe
c-----------------------------------------------------------------------
c     sortie :
c     --------
c     nv est la structure des niveaux
c     les sommets du niveau (i =0,niveau_ sont defini par :
c        (nv(j),j=nv(i),nv(i+1)-1)
c
c     le tableau r(i) n'est modifier que sur les sommets
c       de la composante connexe du graphe contenant la racine
c
c-----------------------------------------------------------------------
      integer racine,n,ptvois(1:n+1),vois(*),nv(0:n+n),r(n),niveau
c
c     on demark tout les sommets non remuneroter
c--------------------------------------------------
      integer i,k,stk,stk1,stk2,s,sv

      do 10 i=1,n
        if(r(i).lt.0) r(i)=0
10    continue
c
c    initialisation
c
      stk       = n-1
      nv(0)     = stk
      stk2      = stk
      niveau    = 0
      stk       = stk + 1
      nv(stk)   = racine
      r(racine) = -1
20    continue
      if(stk2.lt.stk)then
        niveau = niveau + 1
        stk1 = stk2 + 1
        nv(niveau) = stk
        stk2 = stk
c        print *,' ------- niveau =',niveau,' stk=',stk1,stk2
        do 40 k= stk1,stk2
         s = nv(k)
c         print *,'----------------- s=',s
         do 30 i=ptvois(s),ptvois(s+1)-1
c               pour tout les sommets (sv) voisin
c                d'un sommet (s) du niveau precedent
          sv = vois(i)
c          print *,' voisin =',sv
c               si le sommet n'est pas marque on le marque et on l'ajout
          if(r(sv).eq.0) then
            stk = stk + 1
            nv(stk) = sv
            r(sv) = -1
          endif
30       continue
40      continue
        goto 20
      endif
      niveau = niveau - 1
c      call pnv(' gibbsd ',n,nv,niveau)
      end
