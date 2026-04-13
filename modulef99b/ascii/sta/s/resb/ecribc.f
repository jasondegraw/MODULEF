      SUBROUTINE ECRIBC (NDSM,NTDL,B)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: IMPRIMER LES NLI-ERES COLONNES DU TABLEAU B(NDSM,NLI)DE TYPE 
C ---- EN FONCTION DU PARAMETRE IMPRE DU COMMON/TRAVA1/
C ---- VERSION COMPLEXE SIMPLE PRECISION 
C      M EST LE SUPER-TABLEAU DE TRAVAIL
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : TECHSONIC                93 74 94 71 
C D'APRES ECRIBD
C ......................................................................
      COMPLEX B
      DIMENSION B(*)
C100  FORMAT('0',130('*')/T30,                                          #GB
C    +' THE',I6,'  S.D B  VECTORS  '/131('*'))                          #GB
C130  FORMAT(131('*')/)                                                 #GB
C140  FORMAT(' D.L',I10,(T15,4('  B(',I4,') = (',G15.7,',',G15.7,')'))) #GB
C
 100  FORMAT('0',130('*')/T30,                                          #F
     +' LES',I6,' VECTEURS B DE LA S.D B'/131('*'))                     #F
 130  FORMAT(131('*')/)                                                 #F
 140  FORMAT(' D.L',I10,(T15,4('  B(',I4,') = (',G15.7,',',G15.7,')'))) #F
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
C
      WRITE (IMPRIM,100) NDSM
C
C IMPRESSION DES RESULTATS
C
      IF (IABS(IMPRE) .LE. 6) THEN
          NLI = MIN(10,NTDL)
      ELSE IF (IABS(IMPRE) .GT. 6) THEN  
          NLI = NTDL
      END IF
      DO 2  JP=1,NLI
            WRITE (IMPRIM,140) JP,(IA,B(NDSM*(JP-1)+IA),IA=1,NDSM)
 2    CONTINUE
      WRITE (IMPRIM,130)
      END
