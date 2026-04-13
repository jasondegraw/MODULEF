      SUBROUTINE ERRORS (ICODE,CADENA)
C
C-----------------------------------------------------------------------
C     BUT : TRACTAMENT D'UNA ERROR DE PICA A L'ENTRADA D'UNA VALOR
C           ENTIERA (ICODE 1) O REALA (ICODE 2) O CARACTER (ICODE 3).
C-----------------------------------------------------------------------
C     PROGRAMMEUR J.-C. LATIL CNRS-LMA,MARSEILLE  JUIN 1989            :
C-----------------------------------------------------------------------
C
      CHARACTER       CADENA*20,TXT*10
      LOGICAL         OC
      COMMON /CTFAIO/ OC,NCTFA1(4)
C
      IF (ICODE.EQ.1)  THEN
         TXT='ENTIERE'
         IF (OC)  TXT = 'ENTIERA'
         LTXT=7
      ELSE IF (ICODE.EQ.2)  THEN
         TXT='REELLE'
         IF (OC)  TXT = 'REALA'
         LTXT=6
      ELSE IF (ICODE.EQ.3)  THEN
         TXT='OUI OU NON'
         IF (OC)  TXT = 'OC O NON'
         LTXT=10
      ELSE
         TXT='*******'
         LTXT=7
      END IF
      LCHN=1
      DO 1 I=20,1,-1
      IF (CADENA(I:I).NE.' ')  THEN
         LCHN=I
         GO TO 2
      END IF
    1 CONTINUE
*
    2 IMPRIM=IINFO ('I')
      CALL BIP (2)
      IF (OC)  THEN
         WRITE (IMPRIM,'(/1X,18(''*'')/'' LA RESPONSA '''''',A,'''''' NO
     .N RAPRESENTA PAS UNA VALOR '',A,''...''/'' REFORMULATZ VOSTRA RESP
     .ONSA :'')')  CADENA(1:LCHN),TXT(1:LTXT)
      ELSE
         WRITE (IMPRIM,'(/1X,18(''*'')/'' LA REPONSE '''''',A,'''''' NE 
     .- REPRESENTE PAS UNE VALEUR '',A,''...''/'' REFORMULEZ VOTRE REPON
     .SE :'')')  CADENA(1:LCHN),TXT(1:LTXT)
      END IF
C
      END
