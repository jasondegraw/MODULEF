      CHARACTER*80 FUNCTION K_HE()
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER L HEURE HHMNSSFFFFFF
C       HH HEURES, MN MINUTES, SS SECONDES, FFFFFF MICROSECONDES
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
      K_HE = CAS(HH/10+1) // CAS(MOD(HH,10)+1) //
     +       CAS(MN/10+1) // CAS(MOD(MN,10)+1) //
     +       CAS(SS/10+1) // CAS(MOD(SS,10)+1) // '000000'
      END
