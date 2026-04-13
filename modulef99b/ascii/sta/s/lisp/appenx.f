c     f_lisp
      function appenx(s,l)
      integer s,l
c
c     renvoie: appenx = la liste s concatenee avec l
c                 si s = nil : appenx = l
c     elle ne modifie pas la liste l ni s
c
      include 'cmmlistes.ins'
      integer  appenx,last
      external last
c
      appenx=s
      if(appenx.ne.nil)then
        cdr(last(appenx))=l
      else
        appenx=l
      endif
      end
