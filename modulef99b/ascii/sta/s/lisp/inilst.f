c     f_lisp
      subroutine inilst
c
c     initialise les listes
c
      include 'cmmlistes.ins'
c
      integer i
      
      print*,'INILST: Nombre maxi d''elements de liste=',mxlist
      do 1 i=1,mxlist
        cdr(i)=i+1
        car(i)=nil
1     continue
      cdr(mxlist)=nil
      free=1
      end
