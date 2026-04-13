      DOUBLE PRECISION FUNCTION DECOD(STRING,IRES)
      CHARACTER*(*) STRING
      INTEGER IRES
C    EN IN:
C        STRING = CHAINE A DECODER
C    EN OUT:
C        DECOD = VALEUR DE LA CHAINE
C        IRES=0 SI TOUT OK
C====================================================================
      INTEGER I,J,IE,IP
      CHARACTER*128 BUF
      INTEGER LONGG
      EXTERNAL LONGG
      
      IRES=0
      BUF=STRING
      J=LONGG(BUF)
      IF(J.LE.0)THEN
        DECOD=0.
      ELSE
        BUF(J+1:)=' '
        IE=MAX(INDEX(BUF,'e'),INDEX(BUF,'E')
     +        ,INDEX(BUF,'d'),INDEX(BUF,'D'))
        IP=INDEX(BUF,'.')
        IF(IP.LE.0)THEN
          IF(IE.LE.0)THEN
            BUF(J+1:J+1)='.'
          ELSE
            DO 99 I=J,IE,-1
              BUF(I+1:I+1)=BUF(I:I)
99          CONTINUE
            BUF(IE:IE)='.'
          ENDIF
        ENDIF
        READ(BUF,'(BN,G32.16)',ERR=4)DECOD
        RETURN
4       CONTINUE
        DECOD=0.
        IRES=1
      ENDIF
      END
