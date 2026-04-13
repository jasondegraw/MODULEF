      SUBROUTINE ECRTAE(NTAE,TAE,DTAE,LONG,NTY,NI,NUTA,INDIC,LV)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : IMPRESSION DE LA MATRICE TAE(DTAE) DE TYPE NTY DE LONG
C  ---   VARIABLES QUI CORRESPOND AU I-EME ELEMENT DU MAILLAGE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  NUTA : NUMERO DU TABLEAU PARMI LES NTACE TABLEAUX ASSOCIES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA VIDRASCU    INRIA 1978
C                                   MODIFIE 1989
C                                   MODIFIE 1996 POUR PIEZZO
C  ...................................................................
      COMMON/IMPTAE/IMPR1
      DOUBLE PRECISION DTAE
      DIMENSION NTAE(*),TAE(*),DTAE(*)
  100 FORMAT(/' ELEMENT : ',I6,'  , TABLEAU ASSOCIE NUMERO :',I6/)
  101 FORMAT(20I5)
C  201 FORMAT(/6(I5,G15.6))
C  301 FORMAT(/6(I5,D15.6))
  201 FORMAT(/9(I5,G15.6))
  301 FORMAT(/9(I5,D15.6))
  501 FORMAT(' %% ERREUR ECRTAE : TYPE INCONNU DANS',
     +       ' UN TABLEAU DE CONTRAINTES')
      LV1 = LV
      IF (IMPR1 .LE. 6) THEN
         IF (NI .GT. 10) THEN
            LV1 = 1
         ELSE
            LV1 = MIN(LV,10)
         END IF
      END IF
      IMPRIM = IINFO('I')
      CALL TYPMOT(NTY,NBREMO)
      IF (INDIC .EQ. 1) THEN
C
C       CAS STANDARD
C       -----------
        IF ( NBREMO .EQ. 1) THEN
            DO 1 I = 1,LV1
               WRITE (IMPRIM,100)  (NI+I),NUTA
               WRITE (IMPRIM,201) (K,TAE(LV*(K-1)+I),K = 1,LONG/LV)
  1         CONTINUE
        ELSE
            DO 2 I = 1,LV1
                 WRITE (IMPRIM,100)  (NI+I),NUTA
                 WRITE (IMPRIM,301) (K,DTAE(LV*(K-1)+I),K = 1,LONG/LV)
  2         CONTINUE
        END IF
      ELSE
C
C       CAS D UN TABLEAU TYPE CONTRAINTE
C       -------------------------------
        L1    = NTAE(2*LV)
        NTYP2 = NTAE(4*LV)
        CALL TYPMOT(NTYP2,NBRE)
        IA2   = L1*LV/NBRE
        L2    = NTAE(6*LV)*NTAE(LV*5)
        NTYP3 = NTAE(7*LV)
        CALL TYPMOT(NTYP3,NBRE)
        IA3   = NTAE(3*LV)*LV/NBRE
        L3    = (LONG*NBREMO-NTAE(3*LV)*LV)/(NBRE*LV)
        DO 3 I = 1,LV1
          WRITE (IMPRIM,100) (NI+I),NUTA
C         1-ERE PARTIE  (ENTIERS)
C         -----------------------
          WRITE (IMPRIM,101) (NTAE(LV*(K-1)+I),K = 1,L1)
C         2- EME PARTIE - TYPE NTYP2
C         --------------------------
          IF (NTYP2 .EQ. 1) THEN
             WRITE (IMPRIM,101) (NTAE(IA2+LV*(K-1)+I),K=1,L2)
          ELSE IF (NTYP2 .EQ. 2) THEN
             WRITE (IMPRIM,201) (K,TAE(IA2+LV*(K-1)+I),K=1,L2)
          ELSE IF (NTYP2 .EQ. 5) THEN
             WRITE (IMPRIM,301) (K,DTAE(IA2+LV*(K-1)+I),K=1,L2)
          ELSE
            WRITE (IMPRIM,501)
            STOP
          END IF
C         3- EME PARTIE - TYPE NTYP3
C         --------------------------
          IF (NTYP3 .EQ. 1) THEN
             WRITE (IMPRIM,101) (NTAE(IA3+LV*(K-1)+I),K=1,L3)
          ELSE IF (NTYP3 .EQ. 2) THEN
             WRITE (IMPRIM,201) (K,TAE(IA3+LV*(K-1)+I),K=1,L3)
          ELSE IF (NTYP3 .EQ. 5) THEN
             WRITE (IMPRIM,301) (K,DTAE(IA3+LV*(K-1)+I),K=1,L3)
          ELSE
            WRITE (IMPRIM,501)
            STOP
          END IF
  3     CONTINUE
      END IF
      END
