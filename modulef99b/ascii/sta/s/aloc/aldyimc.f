      SUBROUTINE ALDYIMC (M)
C-----------------------------------------------------------------------
C     IDENTIQUE A ALDYIM SAUF QUELLE SUPOSE QUE LES 32 DERNIERS MOTS DES TABLEAUX
C      SONT DES NOMS
C     BUT : IMPRESSION DE L'ALLOCATEUR
C-----------------------------------------------------------------------
C     IN : M(1:LM) TABLEAU DANS LEQUEL ON VEUT ALLOUER LES SOUS TABLEAUX
C-----------------------------------------------------------------------
C    PROGRAMMEUR F.HECHT INRIA LE 13/05/1985
C
      INTEGER NNN,IOUT
      PARAMETER (NNN=5,IOUT=6)
      INTEGER M(*)
      INTEGER LM,I,J,K,LIBRE,LBR,I0,NBESP
      LM = M(2)
      WRITE (M(IOUT),*) 'DUMP OF THE ARRAY''S LINKS '
      WRITE (M(IOUT),*) 'SIZE OF THE ARRAY : ',LM
      I0=1
      I=M(1)
      LIBRE = 0
      NBESP=0
      WRITE(M(IOUT),1000)
      WRITE(M(IOUT),1001)'POSITION','   NEXT  ','PREVIOUS ','NB '
     +          ,'  FREE   ','  FREE   ','ADRESS ',' LENGTH '
     +          ,'NAME'
      WRITE(M(IOUT),1001)
     +       ' ',' ',' ','REF','   UP    ','  DOWN   ',' ',' ',' '
      WRITE(M(IOUT),1000)
1000  FORMAT(1X,111('_'))
1001  FORMAT(' |',A9,2('|',A10),'|',A3,'|',4(A9,'|'),A17,17X,'|')
10    CONTINUE
      IF(I.LE.LM) THEN
        NBESP = NBESP + 1
        IF(M(I).GT.0) THEN
          IF(M(I)-I.GT.M(I+3)+30) THEN
            WRITE(M(IOUT),1002)
     +        I,(M(I+J),J=0,1) ,M(I+2)+1,' ',' ',I+4,M(I+3)
     +        ,(CHAR(M(I+4+M(I+3)+K-1)),K=1,32)

1002      FORMAT(' |',I8,2(' |',I9),' |',I3,2('| ',A7,' ')
     +          ,2('|',I8,' '),'| ',32A1,' |')
          ELSE
            WRITE(M(IOUT),1004)
     +         I,(M(I+J),J=0,1) ,M(I+2)+1,' ',' ',I+4,M(I+3)
1004        FORMAT(' |',I8,2(' |',I9),' |',I3,2('| ',A7,' ')
     +          ,2('|',I8,' '),'| ',32X,' |')
         ENDIF
        ELSE
          WRITE(M(IOUT),1003)I,(M(I+J),J=0,1),'0',M(I+2),M(I+3),' '
     +               ,-M(I)-I-4,(' ',K=1,32)
1003      FORMAT(' |',I8,2(' |',I9),' | ',A1,2(' |',I8)
     +          ,' | ',A7,' |',I8,' | ',32A1,' |')
          LIBRE = LIBRE +  1
        ENDIF
        IF(ABS(M(I)).LE.I) THEN
         WRITE (M(IOUT),*) 'FATAL ERROR ALDYIM: ERROR  DURING '
     &                    ,'LINKS '
         RETURN
        ENDIF
        IF(I0.NE.M(I+1)) THEN
          WRITE (M(IOUT),*) 'FATAL ERROR ALDYIM : ERROR DURING '
     &                      ,'DOWN LINKS'
          RETURN
        ENDIF
        I0=I
        I=ABS(M(I))
        GOTO 10
      ENDIF
      WRITE(M(IOUT),1000)
      WRITE (M(IOUT),*) ' NUMBER OF OCCUPATED CELLS',NBESP-LIBRE
      WRITE (M(IOUT),*) ' NUMBER OF FREE CELLS ',LIBRE
      IF(LIBRE.GT.0) THEN
        WRITE (M(IOUT),*) ' VERIFICATION OF THE FREE LINKS'
        I = M (3)
        I0= 1
        DO 20 LBR=1,LIBRE
         IF(I.LE.0.OR.I.GT.M(2)-3) THEN
           WRITE (M(IOUT),*) 'FATAL ERROR ALDYIM'
     +            ,': ERROR  IN FREE LINKS'
           RETURN
         ENDIF
         IF(M(I+3).NE.I0) THEN
          WRITE (M(IOUT),*) 'FATAL ERROR ALDYIM : ERROR IN '
     &                     ,'FREE LINKS'
     +          ,' AVAL '
          RETURN
         ENDIF
         I0=I
         I=M(I+2)
20      CONTINUE
        IF(I.NE.1)THEN
         WRITE (M(IOUT),*) 'FATAL ERROR ALDYIM : ERROR IN '
     &                    ,'FREE LINKS'
         RETURN
        ENDIF
      ENDIF
      END
