      character*12 function ygtype(g)
      integer g

      integer mxtype
      parameter(mxtype=19)
      character*11 types(-1:mxtype)
      integer codop,typ

      data types(-1)/'VIDE'/
      data types(0)/'NIL'/
      data types(1)/'adresse'/
      data types(2)/'chaine'/
      data types(3)/'bool'/
      data types(4)/'entier'/
      data types(5)/'reel'/
      data types(6)/'double'/
      data types(7)/'label'/
      data types(8)/'proc'/
      data types(9)/'p_bool'/
      data types(10)/'p_entier'/
      data types(11)/'p_reel'/
      data types(12)/'p_double'/
      data types(13)/'f_entier'/
      data types(14)/'f_reel'/
      data types(15)/'f_bool'/
      data types(16)/'f_double'/
      data types(17)/'f_chaine'/
      data types(18)/'dynamique'/
      data types(19)/'f_dynamique'/

      if(abs(g).ge.1000)then
        codop=mod(abs(g),1000)
        typ=(abs(g)-codop)/1000
      else
        typ=abs(g)
      endif
      if(typ.gt.mxtype.or.typ.lt.-1)then
c         print*,'ERREUR YGTYPE  TYPE FAUX',typ
         ygtype='T_FAUX'
         return
      endif
      ygtype=types(typ)
c      print*,'ygtype: g=',g,' typ=',typ,' codop=',codop
      end
