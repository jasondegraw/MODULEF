      subroutine lsort1(tete,l,key,n)
      integer n,tete
      integer l(n)
      real key(n)
c  
c     en entree:
c        l est une liste qui chaine certains elements de valeurs key
c        la tete de liste est "tete" la fin est donnee par l(i)=0
c     en sortie
c       l est une liste qui donne les elements precedements chaines
c         de key tries  par ordre croissant
c       la tete de liste est "tete" la fin est donnee par l(i)=0
c
c     Cf.    list merge sort  ( knuth tome 3 p 166)
c
      integer i,k,s,t,p,q
      integer tail  
c     
      if(tete.eq.0)return  
      p=tete 
      s=l(tete)
      l(tete)=0
      if(s.eq.0)return     
      tail=s
      q=tail
      s=l(tail)
      l(tail)=0
      k=0
      do while(s.ne.0)
        i=l(s)
        l(s)=0
        if(k.eq.0)then
          l(p)=-s
          p=s
        else 
          l(q)=-s
          q=s
        endif
        k=mod(k+1,2)
        s=i
      enddo

2     continue
      s=0
      t=n+1
      p=tete
      q=tail
      if(q.eq.0)return
c
3     continue
      if(key(p).le.key(q))then
c       L4
        if(s.eq.0)then
          tete=sign(p,tete)
        elseif(s.eq.n+1)then
          tail=sign(p,tail)
        else
          l(s)=sign(p,l(s))
        endif
        s=p
        p=l(p)
        if(p.gt.0)goto 3
c       L5
        l(s)=q
        s=t
51      continue
          t=q
          q=l(q)
        if(q.gt.0)goto 51
      else
c       L6
        if(s.eq.0)then
          tete=sign(q,tete)
        elseif(s.eq.n+1)then
          tail=sign(q,tail)
        else
          l(s)=sign(q,l(s))
        endif
        s=q
        q=l(q)
        if(q.gt.0)goto 3
c       L7
        l(s)=p
        s=t
71      continue
          t=p
          p=l(p)
        if(p.gt.0)goto 71
      endif
c     L8
      p=-p
      q=-q
      if(q.ne.0)then
        goto 3
      else
        if(s.eq.0)then
          tete=sign(p,tete)
        elseif(s.eq.n+1)then
          tail=sign(p,tail)
        else
          l(s)=sign(p,l(s))
        endif
        l(t)=0
        goto 2
      endif
      end
