      SUBROUTINE COREA1 (MAI2,MAIC,MAIL,COOR4,NE,NG3,NG4,NG5,NG7)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : IDEM QUE COREAS MAIS AVEC MAIL ET COOR AU LIEU DE NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT B MULLER - INRIA - 1987
C  ...................................................................
      DIMENSION MAI2(*),MAIC(*),MAIL(*),NG3(*),NG4(*),NG5(3,*),NG7(*)
      INTEGER   COOR4(*)
      DIMENSION C(100),NO(100),NP(100),NR(100)
      DIMENSION KAIF(2,30),KIP(6)
      DATA KIP/0,6,15,27,28,30/
      DATA KAIF/3,1, 4,1, 2,1, 2,3, 3,4, 4,2,
     +          3,1, 5,1, 2,1, 2,3, 3,5, 5,2, 4,3, 4,5, 4,2,
     +          3,1, 5,1, 6,1, 2,1, 2,3, 3,5, 5,6, 6,2, 4,3, 4,5, 4,6,
     +          4,2,
     +          0,0, 1,2, 2,3/
 1001 FORMAT(' %% ERREUR COREA1: IE =',I9,' IA = ',I9,' IF1 = ',I9,
     +         ' IF2 = ',I9)
      IMPRIM = IINFO('IMPRIMANTE')
      I5=1
      J3=0
      DO 100 IE=1,NE
         J3=J3+1
         CALL CLMAI5 (MAI2,MAIC,MAIL,COOR4,I5,NTYE,NDSDE,NNO,NO,NPO,NP,C
     +                    ,NR,NCGE,0)
         IF(NCGE.LE.4) THEN
           NBFE = 1
           IF1  = NG3(J3+1)
           JF1  = IABS(IF1) +1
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
C         CAS TRIANGLE OU QUADRANGLE   : DANS LE CAS D'UN TRIANGLE A PLU
C              DE 3 ARETES  OU D'UN QUADRANGLE A PLUS DE 4 ARETES
C              ON AFFEECTE LE MEME NUMERO DE REFERENCES AUX ARETES D'UN
             NSOME = NBSOME(NCGE)
             NAF2 = NNO /NSOME
             NBAR = NAF1/NAF2
             DO 9 I = 1 ,NBAR
               DO 9 J = 1 , NAF2
                NUMAR = IABS(NG4(JF1+ NAF2 * (I-1) + J))
                NG5(3,NUMAR) = NR(NSOME+I)
    9       CONTINUE
           ENDIF
         ELSE
           IT=NCGE-4
           IREA=NBSOME(NCGE)
           II1=KIP(IT)+1
           II2=KIP(IT+1)
           ITER=NNO/NBSOME(NCGE)
           NBFE=NG3(J3)
           DO 50 IA=II1,II2
              IREA=IREA+1
              IDEP1 = 1
              IF1=NG3(J3+KAIF(1,IA))
              IF2=NG3(J3+KAIF(2,IA))
              JF1=IABS(IF1)+1
              JF2=IABS(IF2)+1
              NAF1=IABS(NG4(JF1))
              NAF2=IABS(NG4(JF2))
              DO 51 IA1=1,ITER  
                 IF ( NCGE .EQ. 9 ) GO TO 20
                 DO 10 I1=IDEP1,NAF1
                    DO 10 I2=1,NAF2
                    IF(IABS(NG4(JF1+I1)).NE.IABS(NG4(JF2+I2))) GOTO 10
                       GOTO 20
   10            CONTINUE
                 WRITE(IMPRIM,1001) IE,IA,IF1,IF2
                 CALL ARRET(85)
   20            CONTINUE
                 NUMAR=IABS(NG4(JF1+I1))
                 NG5(3,NUMAR)=NR(IREA)
                 IDEP1 = I1+1
   51         CONTINUE
   50      CONTINUE
         ENDIF
         J3=J3+NBFE+1
         DO 70 LS=1,NNO
            NG7(NO(LS))=NR(LS)
   70    CONTINUE
  100 CONTINUE
      END
