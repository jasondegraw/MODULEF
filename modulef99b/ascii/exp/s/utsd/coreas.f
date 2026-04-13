      SUBROUTINE COREAS(M,IANOP2,IANOP4,IANOP5,NE,NG3,NG4,NG5,NG7,NA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C  ...................................................................
C PROGRAMMEUR : F. HECHT - INRIA - 1983
      DIMENSION M(*),NG3(*),NG4(*),NG5(3,*),NG7(*)
      DIMENSION C(24),NO(20),NP(8),NR(26)
      DIMENSION KAIF(2,27),KIP(4)
      DATA KIP/0,6,15,27/
      DATA KAIF/3,1, 4,1, 2,1, 2,3, 3,4, 4,2,
     +          3,1, 5,1, 2,1, 2,3, 3,5, 5,2, 4,3, 4,5, 4,2,
     +          3,1, 5,1, 6,1, 2,1, 2,3, 3,5, 5,6, 6,2, 4,3, 4,5, 4,6
     +         ,4,2/
 1001 FORMAT(' %% ERREUR COREAS: IE =',I9,' IA = ',I9,' IF1 = ',I9,
     +         ' IF2 = ',I9)
 1002 FORMAT(' ## WARNING COREAS: ON NE RETOUVE PAS L''ARETE ',
     +            'D''EXTREMITE',I9,'  ',I9)
      IMPRIM = IINFO('IMPRIMANTE')
      I5=IANOP5
      J3=0
      DO 100 IE=1,NE
         J3=J3+1
         CALL CLNOPO (M,M,IANOP2,IANOP4,I5,NCGE,NDSDE,NNO,NO,
     +                NPO,NP,C,NR)
         IF (NCGE .LE. 4 ) THEN
           NBFE = 1
           IF1  = NG3(J3+1)
           JF1 = IABS(IF1) +1
           NAF1 = NG4(JF1)
           IF (NCGE .EQ. 2) THEN
             DO 8 I = 1 , NAF1
                NUMAR = IABS(NG4(JF1+I))
C        CAS D'UN ELEMENT LINEIQUE : IL NI A PAS DE REFERENCE D'ARETE
C        JUSTE DES REFERENCES DE SOUS DOMAINE
                NG5(3,NUMAR) = 0
    8        CONTINUE
           ELSE
C
C         CAS TRIANGLE OU QUADRANGLE   : DANS LE CAS NOPO ON S'INTERDIT
C           LE CAS D'UN TRIANGLE A PLUS DE 3 ARETES (VOIR COREA1) OU D'U
C            QUADRANGLE A PLUS DE 4 ARETES
C
             DO 9 I = 1 ,NAF1
               NUMAR = IABS(NG4(JF1+I))
               NG5(3,NUMAR) = NR(NPO+I)
    9       CONTINUE
           ENDIF
         ELSE
           IT=NCGE-4
           IREA=2*(IT+1)
           II1=KIP(IT)+1
           II2=KIP(IT+1)
           NBFE=NG3(J3)
           DO 50 IA=II1,II2
             IREA=IREA+1
             IF1=NG3(J3+KAIF(1,IA))
             IF2=NG3(J3+KAIF(2,IA))
             JF1=IABS(IF1)+1
             JF2=IABS(IF2)+1
             NAF1=IABS(NG4(JF1))
             NAF2=IABS(NG4(JF2))
             DO 10 I1=1,NAF1
                DO 10 I2=1,NAF2
                   IF(IABS(NG4(JF1+I1)).NE.IABS(NG4(JF2+I2))) GOTO 10
                   GOTO 20
   10        CONTINUE
             WRITE(IMPRIM,1001) IE,IA,IF1,IF2
             CALL ARRET(85)
   20        CONTINUE
             NUMAR=IABS(NG4(JF1+I1))
             NG5(3,NUMAR)=NR(IREA)
   50     CONTINUE
         ENDIF
         J3=J3+NBFE+1
         DO 70 LS=1,NPO
            NG7(NP(LS))=NR(LS)
   70    CONTINUE
  100 CONTINUE
      END
