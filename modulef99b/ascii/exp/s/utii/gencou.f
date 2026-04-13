      SUBROUTINE GENCOU(M,NZNOPO,NFIC,NCOU)
      DIMENSION M(*),NZNOPO(19)
      CHARACTER*4 CHAR4,NAME,BUFF
C      ---   VOIR SI LA S.D. CONTIENT DES COURBES :
      NCOU = 0
      IANOP0 = NZNOPO(3)
      NTAB   = M(IANOP0 + 31 )
      IF ( NTAB .EQ. 0 ) THEN
        WRITE (NFIC,'(A4)') 'FIN '
        RETURN
      ENDIF
      IANOP1 = NZNOPO(6)
      DO 421 ITAB=1,NTAB
         NOMT = M(IANOP1 + 22*(ITAB-1) )
         NAME = CHAR4(NOMT)
         IF ( NAME(1:2) .NE. 'CF' ) GOTO 421
C        --- LE TABLEAU ASSOCIE ITAB CONTIENT UNE COURBE
         NCOU = NCOU + 1
         IAD = IANOP1 + 22*(ITAB-1)
         IAS = M(IAD + 1 )
C         L   = M(IAD + 2 )      OPTIM
         BUFF = CHAR4(M(IAS))
         READ (BUFF,'(I4)',ERR=100) NBREC
         IAS = IAS + 1
         DO 423 J=1,NBREC
            BUFF = CHAR4(M(IAS))
            READ (BUFF,'(I4)',ERR=200) LREC
            WRITE (NFIC,'(18A4)') ( M(IAS+I),I=1,LREC )
            IAS = IAS + LREC + 1
  423    CONTINUE
  421 CONTINUE
      WRITE (NFIC,'(A4)') 'FIN '
      RETURN

100   CONTINUE
      PRINT*,' ERREUR 100 GENCOU READ INTERNE DE BUFF; "',BUFF,'"'
      PRINT*,'   IAS=',IAS,' IAD=',IAD
      RETURN
200   CONTINUE
      PRINT*,' ERREUR 200 GENCOU READ INTERNE DE BUFF; "',BUFF,'"'
      PRINT*,'   IAS=',IAS
      RETURN
      END
