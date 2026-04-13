c     f_lisp
      function append(s,l)
      integer s,l
c
c     renvoie: append = la concatenation de s et de l
c     elle ne modifie pas la liste s ni l
c
      include 'cmmlistes.ins'
      integer  append,last,copy
      external last,copy
c
      append=copy(s)
      if(append.ne.nil)then
        cdr(last(append))=copy(l)
      else
        append=copy(l)
      endif
      end
