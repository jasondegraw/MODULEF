      function copy(s)
      integer s
c
c     renvoie: copy = une copie de s
c     elle ne modifie pas la liste s
c
      include 'cmmlistes.ins'
      integer copy,revers,nrever
      external revers,nrever
c
 
      copy=revers(s)
      copy=nrever(copy)
      end
