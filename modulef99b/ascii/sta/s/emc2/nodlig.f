      subroutine nodlig(ptlign,nbnood)
      integer ptlign,nbnood
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external lngelm
      real  lngelm
 
      integer pt,pt1,nbn,snbn,nbint
      real dist1,dist2
 
c        repartie le nombre d'intervals nbnood sur
c        les differentes parties de la ligne ptlign
c
         pt=ptlign
         dist1=0.
         nbn=0
1200     continue
         if(pt.ne.nil)then
           pt1=car(pt)
           nbn=nbn+nbnode(pt1)-1
c          cumul des abcisses curvilignes
           dist1=dist1+lngelm(pt1)
           pt=cdr(pt)
           goto 1200
         endif
            
c         print*,'nodlig: nbn=',nbn,' nbnood=',nbnood
         if(nbn.eq.nbnood)return
         nbn=nbnood
         pt=ptlign
1201     continue
         if(pt.ne.nil)then
           pt1=car(pt)
           if(cdr(pt).eq.nil)then
c            on affecte le residu si c'est le dernier element de la lign
             snbn=nbn+1
             call nodelm(pt1,snbn)
           else
c            nombre d'intervals proportionellement a l'abcisse curvilign
             dist2=lngelm(pt1)
             nbint=nint(nbnood*(dist2/dist1))
c            affect le nombre d'intermediaires snbn=nbint+1
             snbn=nbint+1
             call nodelm(pt1,snbn)
             nbint=snbn-1
             nbn=nbn-nbint
           endif
           pt=cdr(pt)
           goto 1201
         endif
      return
      end
