      character*12 function ygcode(g) 
      integer g

      integer mxcod
      parameter(mxcod=52)
      character*12 codes(0:mxcod)  
      integer codop

      data codes(0)/'CODOP NULL'/
      data codes(1)/'add1'/
      data codes(2)/'sub1'/
      data codes(3)/'add2'/
      data codes(4)/'sub2'/
      data codes(5)/'mul'/
      data codes(6)/'div'/
      data codes(7)/'expp'/
      data codes(8)/'egal'/
      data codes(9)/'ou'/
      data codes(10)/'et'/
      data codes(11)/'lt'/
      data codes(12)/'gt'/
      data codes(13)/'eq'/
      data codes(14)/'ge'/
      data codes(15)/'le'/
      data codes(16)/'not'/
      data codes(17)/'pushid'/
      data codes(18)/'PUSHCT'/
      data codes(19)/'if_not_goto'/
      data codes(20)/'goto'/
      data codes(21)/'foncin'/
      data codes(22)/'print'/
      data codes(23)/'push adr'/
      data codes(24)/'ne'/
      data codes(25)/'offset'/
      data codes(26)/'return'/
      data codes(27)/'stop'/
      data codes(28)/'call'/
      data codes(29)/'STORE'/
      data codes(30)/'deb_proc'/
      data codes(31)/'ranger'/
      data codes(32)/'wait'/
      data codes(33)/'33_INCONNU'/
      data codes(34)/'STRING'/
      data codes(35)/'PUSHST'/
      data codes(36)/'pushta'/
      data codes(37)/'push_adr_tab'/
      data codes(38)/'fortran'/
      data codes(39)/'for'/
      data codes(40)/'goto indexe'/
      data codes(41)/'flush'/
      data codes(42)/'set_io_etiq'/
      data codes(43)/'open'/
      data codes(44)/'close'/
      data codes(45)/'read'/
      data codes(46)/'read_buf'/
      data codes(47)/'conc2'/
      data codes(48)/'substr'/
      data codes(49)/'ioerr'/
      data codes(50)/'ioend'/
      data codes(51)/'fonctgraph'/
      data codes(52)/'pause'/

      codop=mod(abs(g),1000)
      if(codop.gt.mxcod.or.codop.lt.0)then
c         print*,'ERREUR YGCODE CODOP FAUX',codop
         ygcode='C_FAUX'
         return
      endif
      ygcode=codes(codop)
      end
