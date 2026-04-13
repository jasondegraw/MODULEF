      subroutine gibbs2 (n,record,criter)
      integer record(n)
      integer criter(*)
c
c     trie record selon les valeurs de criter(record(.)) croissantes
c
      integer i,l,r,j,n
      integer rec
      integer crit
c
      if(n.le.1) return
      l=n/2+1
      r=n
2     if(l.le.1)goto 20
      l=l-1
      rec=record(l)
      crit=criter(rec)
      goto 3
20    continue
      rec=record(r)
      crit=criter(rec)
      record(r)=record(1)
      r=r-1
      if(r.eq.1)goto 999
3     j=l
4     i=j
      j=2*j
      if(j-r.lt.0)then
        goto 5
      elseif(j.eq.r)then
        goto 6
      else
        goto 8
      endif
5     if(criter(record(j)).lt.criter(record(j+1))) j=j+1
6     if(crit.ge.criter(record(j))) goto 8
      record(i)=record(j)
      goto 4
8     record(i)=rec
      goto 2
999   record(1)=rec
      return
      end
