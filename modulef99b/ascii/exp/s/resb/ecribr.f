      SUBROUTINE ECRIBR (M,NTYB,NDSM,NTDL,B)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                        UTILITAIRE ECRIBR
C                        ----------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: IMPRIMER LES NLI-ERES COLONNES DU TABLEAU B(NDSM,NLI)DE TYPE NTYB
C ---- EN FONCTION DU PARAMETRE IMPRE DU COMMON/TRAVA1/
C      M EST LE SUPER-TABLEAU DE TRAVAIL
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C MODIFICATION : AOUT 90 ++
C ......................................................................
      DIMENSION B(*),M(*)
 100  FORMAT('0',130('*')/T30,
     +' LES',I6,' VECTEURS B DE LA S.D B'/131('*'))
 130  FORMAT(131('*')/)
 140  FORMAT(' D.L',I10,(T15,4('  B(',I4,')=',G15.7)))
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
C
      WRITE (IMPRIM,100) NDSM
C
C IMPRESSION DES RESULTATS
C
      IF (IABS(IMPRE) .LE. 6) THEN
C          NLI = MIN(10,NTDL)      OPTIM
      ELSE IF (IABS(IMPRE) .GT. 6) THEN  
          NLI = NTDL
          DO 2  JP=1,NLI
            WRITE (IMPRIM,140) JP,(IA,B(NDSM*(JP-1)+IA),IA=1,NDSM)
 2       CONTINUE
         WRITE (IMPRIM,130)
      ENDIF
      END
