      CHARACTER*80 FUNCTION K_D_JO()
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER LA DATE AAMMJJ
C         AA ANNEE, MM MOIS, JJ JOUR
C     *** VERSION HP-UX ***
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MICHEL AUBOURG : LCOM LA356 LIMOGES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
$ALIA+ C_DATE='C_DATE'(%REF,%REF,%REF,%REF,%REF,%REF)
      INTEGER AA,MM,JJ,HH,MN,SS
      CHARACTER*1 CAS(10)
      DATA CAS/'0','1','2','3','4','5','6','7','8','9'/
      CALL C_DATE(AA,MM,JJ,HH,MN,SS)
      K_D_JO = CAS(AA/10+1) // CAS(MOD(AA,10)+1) //
     +         CAS(MM/10+1) // CAS(MOD(MM,10)+1) //
     +         CAS(JJ/10+1) // CAS(MOD(JJ,10)+1)
      END
