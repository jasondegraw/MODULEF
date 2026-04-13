      subroutine gibbs1 (n,record,ptvois)
c-----------------------------------------------------------------------
c     routine appele par gibbs0
c-----------------------------------------------------------------------
c     but: trie record (ensemble de n sommet) telle que l'ordre des somm
c     soit croissant (ordre du sommet i est ptvois(i+1)-ptvois(i))
c-----------------------------------------------------------------------
      integer record(n)
      integer ptvois(*)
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
      crit=ptvois(record(l)+1)-ptvois(record(l))
      goto 3
20    continue
      rec=record(r)
      crit=ptvois(record(r)+1)-ptvois(record(r))
      record(r)=record(1)
      r=r-1
      if(r.eq.1)goto 999
3     j=l
4     i=j
      j=2*j
      if(j-r) 5,6,8
5     if(    ptvois(record(j  )+1)-ptvois(record(j  ))
     +   .lt.ptvois(record(j+1)+1)-ptvois(record(j+1)) ) j=j+1
6     if(crit.ge.ptvois(record(j)+1)-ptvois(record(j))) goto 8
      record(i)=record(j)
      goto 4
8     record(i)=rec
      goto 2
999   record(1)=rec
      return
      end
