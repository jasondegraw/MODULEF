      subroutine lsort(l,key,n)
      integer n
      integer l(0:n+1)
      real key(0:n+1)
c     en entree:
c       key est un tableau de n valeurs dimentione entre 0 et n+1
c     en sortie:
c       l est une liste qui donne key trie  par ordre croissant
c       la tete de liste est en l(0) la fin est donnee par l(i)=0
c
c     Cf.   list merge sort  ( knuth tome 3 p 166)
c
      integer i,s,t,p,q
c
      l(0)=1
      l(n+1)=2
      do i=1,n-2
        l(i)=-(i+2)
      enddo
      l(n-1)=0
      l(n)=0

2     continue
      s=0
      t=n+1
      p=l(s)
      q=l(t)
      if(q.eq.0)return
c
3     continue
      if(key(p).le.key(q))then
c       L4
        l(s)=sign(p,l(s))
        s=p
        p=l(p)
        if(p.gt.0)then
          goto 3
        else
          l(s)=q
          s=t
51        continue
            t=q
            q=l(q)
          if(q.gt.0)goto 51
        endif
      else
c       L6
        l(s)=sign(q,l(s))
        s=q
        q=l(q)
        if(q.gt.0)then
          goto 3
        else
          l(s)=p
          s=t
71        continue
            t=p
            p=l(p)
          if(p.gt.0)goto 71
        endif
      endif
c     L8
      p=-p
      q=-q
      if(q.ne.0)then
        goto 3
      else
        l(s)=sign(p,l(s))
        l(t)=0
        goto 2
      endif
      end
