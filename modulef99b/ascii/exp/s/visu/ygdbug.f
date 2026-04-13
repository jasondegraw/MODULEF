      subroutine ygdbug(gener,sizgen,mem,rmem,dmem,sizmem)
c
c     imprime en clair le contenu du buffer de generation
c
      integer sizmem,sizgen
      integer gener(sizgen),mem(sizmem)
      real    rmem(sizmem)
      double precision dmem(sizmem/2)
      include 'td2d_params.ins'
c==================================================================
      integer pt,i,codop,typ
      character*1 indir
      external ygcode,ygtype
      character*12 ygcode
      character*12  ygtype

      print*,'############### debug code generer ###############'
      print*,'debut en:',gener(1),' taille du genere:',gener(2)
      print*,'taille memoire necessaire pour execution:',mem(1)
      print*,'    CONTENU DE LA MEMOIRE'
      do i=1,mem(1)
         if(mem(i).lt.128.and.mem(i).gt.31)then
           print*,'      ',i,'   ',mem(i),'     ''',char(mem(i)),''''
         else
           print*,'      ',i,'   ',mem(i),'    ',rmem(i)
     +           ,'     ',dmem(i+1/2)
         endif
      enddo
      print*,'     CODE GENERE'
      pt=3
9999  continue
      if(pt.eq.gener(1))then
        print*,'.......... premiere instruction executable ........'
      endif
      indir=' '
      if(gener(pt).lt.0)then
        indir='*'
      endif
      codop=mod(abs(gener(pt)),1000)
      typ=(abs(gener(pt))-codop)/1000
      print*,'pt:',pt,'    ',indir,'[',ygcode(gener(pt)),']   '
     +      ,ygtype(gener(pt))
      if(codop.eq.0)then
         pt=pt+1
         goto 1000
      endif
      goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23
     & ,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,43,44
     + ,45,46,47,48,49,50,51,52
     +  ),codop
      print*,'####ERREUR CODOP INCONNU ',gener(pt),' EN ',pt
      print*,'          codop=',codop
      pt=pt+1
      goto 1000
c
1     continue
c      'add1'
        pt=pt+1
        goto 1000

2     continue
c      'sub1'
        pt=pt+1
        goto 1000

3     continue
c      'add2'
        pt=pt+1
        goto 1000

4     continue
c      'sub2'
        pt=pt+1
        goto 1000

5     continue
c      'mul'
        pt=pt+1
        goto 1000

6     continue
c      'div'
        pt=pt+1
        goto 1000

7     continue
c      'expp'
        pt=pt+1
        goto 1000

8     continue
c      'egal'
        pt=pt+1
        goto 1000

9     continue
c      'ou'
        pt=pt+1
        goto 1000

10    continue
c      'et'
        pt=pt+1
        goto 1000

11    continue
c      'lt'
        pt=pt+1
        goto 1000

12    continue
c      'gt'
        pt=pt+1
        goto 1000

13    continue
c      'eq'
        pt=pt+1
        goto 1000

14    continue
c      'ge'
        pt=pt+1
        goto 1000

15    continue
c      'le'
        pt=pt+1
        goto 1000

16    continue
c      'not'
        pt=pt+1
        goto 1000

17    continue
c      'pushid'
        print*,'         ',gener(pt+1)
        pt=pt+2
        goto 1000

18    continue
        print*,'ERREUR CODOP INCONNU 18'
        pt=pt+1
        goto 1000

19    continue
c      'if_not_goto'
        print*,'         ',gener(pt+1)
        pt=pt+2
        goto 1000

20    continue
c      'goto'
        print*,'         ',gener(pt+1)
        pt=pt+2
        goto 1000

21    continue
c      'fonction_interne nombre de parametres='
        print*,'         nombre parametres',gener(pt+1)
     &        ,' numero de la fonction=',gener(pt+2)-500
        pt=pt+3
        goto 1000

22    continue
c      'print'
        pt=pt+1
        goto 1000

23    continue
c      'pushad'
        print*,'         ',gener(pt+1)
        pt=pt+2
        goto 1000

24    continue
c      'ne'
        pt=pt+1
        goto 1000

25    continue
c      'offset'
        print*,'         nombre d''indices',gener(pt+1)
        print*,'         adresse',gener(pt+2)
        pt=pt+3
        goto 1000

26    continue
c      'return'
        print*,'         adresse=',gener(pt+1)
        pt=pt+2
        goto 1000

27    continue
c      'stop'
        print*,'         nombre parametres',gener(pt+1)
        pt=pt+1
        goto 1000

28    continue
c      'call'
        print*,'         ',gener(pt+1)
        pt=pt+2
        goto 1000

29    continue
c      'store'
        print*,'         ',gener(pt+1)
        pt=pt+2
        goto 1000

30    continue
c      'deb_proc nombre de parametres de l'appel en stack'
c      'deb_proc nombre de parametres declare',gener(pt+1)
        pt=pt+1
        print*,'     nombre de parametres=',gener(pt)
        do i=1,gener(pt)
          pt=pt+1
          print*,'     parametre',i,' =',gener(pt)
        enddo
        pt=pt+1
        goto 1000

31    continue
c      'ranger'
        print*,'         ',gener(pt+1)
        pt=pt+2
        goto 1000

32    continue
c      'wait'
        pt=pt+1
        goto 1000

33    continue
        print*,'ERREUR CODOP INCONNU 33'
        pt=pt+1
        goto 1000

34    continue
        print*,'ERREUR CODOP INCONNU 34'
        pt=pt+1
        goto 1000

35    continue
        print*,'ERREUR CODOP INCONNU 35'
        pt=pt+1
        goto 1000

36    continue
c       push_id_tableau
        print*,'         ',gener(pt+1)
        pt=pt+2
        goto 1000

37    continue
c      'push_adr_tableau'
        print*,'         ',gener(pt+1)
        pt=pt+2
        goto 1000

38    continue
c      'fortran'
        pt=pt+1
        goto 1000

39    continue
c      'for'
        print*,'         ',gener(pt+1)
        pt=pt+2
        goto 1000

40    continue
c      'goto indexe'
        print*,'         ',gener(pt+1)
        pt=pt+2
        goto 1000

41    continue
c      'flush'
        pt=pt+1
        goto 1000

42    continue
c      'set_io_etiq'
        pt=pt+1
        goto 1000

43    continue
c      'open'
        pt=pt+1
        goto 1000

44    continue
c      'close'
        pt=pt+1
        goto 1000

45    continue
c      'read'
        pt=pt+1
        goto 1000

46    continue
c      'read_buf'
        pt=pt+1
        goto 1000

47    continue
c      'conc2'
        pt=pt+1
        goto 1000

48    continue
c      'substr'
        pt=pt+1
        goto 1000

49    continue
c      'ioerr'
        print*,'      adresse=',gener(pt+1)
        pt=pt+2
        goto 1000

50    continue
c      'ioend'
        print*,'      adresse=',gener(pt+1)
        pt=pt+2
        goto 1000

51    continue
c      'fonctions graphique'
        print*,'         nombre parametres',gener(pt+1)
     &        ,' numero de la fonction=',gener(pt+2)-1000
        pt=pt+3
        goto 1000
       
52    continue
c       'pause'
        print*,'         nombre parametres',gener(pt+1)
        pt=pt+2
        goto 1000

1000  continue
      if(pt.le.gener(2))goto 9999
      print*,'############## fin de debug ##########################'
      end
