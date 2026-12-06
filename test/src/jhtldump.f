      PROGRAM JHTLDP
C-----------------------------------------------------------------------
C Writes the hit labels of the pattern recognition (bank JHTL) of all
C events of a BOS file written by SUPERV, for test/check_patr_1984.py:
C   EVT run event number-of-tracks PATR-bank-number
C   HIT run event number-of-hits track1 track2 ...  (two per hit)
C usage: jhtldump <BOS file> <output file> tape|redo
C With "tape" the JHTL banks come from the tape (written on a big-endian
C machine; HEADFX does not swap JHTL), so that the two half-words of each
C word are exchanged on a little-endian host; with "redo" they were made
C on this host. The track number of a label is (half-word / 2) AND 127.
C-----------------------------------------------------------------------
      IMPLICIT NONE
      INTEGER MBOS
      PARAMETER (MBOS=80000)
      INTEGER IW(MBOS)
      INTEGER*2 HW(MBOS*2)
      COMMON /BCS/ IW
      EQUIVALENCE (HW(1),IW(1))
      INTEGER IBLN
      CHARACTER*256 FNAME, ONAME, CARG
      INTEGER IOS, NPH, NPATR, NPJ, NH, J, IA, IB, ISW, NBK, NTR
      INTEGER IRUN, IEVN
      INTEGER IT(20000)
      INTEGER*4 I4
      INTEGER*2 I2(2)
      EQUIVALENCE (I4,I2(1))
      CALL GET_COMMAND_ARGUMENT(1,FNAME)
      CALL GET_COMMAND_ARGUMENT(2,ONAME)
      CALL GET_COMMAND_ARGUMENT(3,CARG)
      ISW=0
      I4=1
      IF (CARG(1:4).EQ.'tape' .AND. I2(1).EQ.1) ISW=1
      CALL BINT(MBOS,MBOS/2,MBOS/8,0)
      OPEN(2,FILE=FNAME,STATUS='OLD',FORM='UNFORMATTED',IOSTAT=IOS)
      IF (IOS.NE.0) STOP 2
      OPEN(3,FILE=ONAME,STATUS='REPLACE')
   10 CONTINUE
      CALL BDLG
      CALL BREAD(2,*900,*900)
      NPH=IW(IBLN('HEAD'))
      IF (NPH.LE.0) GO TO 10
      IRUN=HW(NPH*2+10)
      IEVN=HW(NPH*2+11)
      NPATR=IW(IBLN('PATR'))
      IF (NPATR.LE.0) GO TO 10
      NTR=IW(NPATR+2)
      NBK=IW(NPATR-2)
      WRITE(3,'(A,4I8)') 'EVT',IRUN,IEVN,NTR,NBK
      NPJ=IW(IBLN('JHTL'))
      IF (NPJ.LE.0) GO TO 10
      NH=IW(NPJ)-1
      IF (NH.GT.10000) NH=10000
      DO 30 J=1,NH
        IA=HW(NPJ*2+3+2*(J-1))
        IB=HW(NPJ*2+4+2*(J-1))
        IF (ISW.EQ.1) THEN
          IA=HW(NPJ*2+4+2*(J-1))
          IB=HW(NPJ*2+3+2*(J-1))
        ENDIF
        IT(2*J-1)=IAND(ISHFT(IA,-1),127)
        IT(2*J)=IAND(ISHFT(IB,-1),127)
   30 CONTINUE
      WRITE(3,'(A,3I8,20000I4)') 'HIT',IRUN,IEVN,NH,(IT(J),J=1,2*NH)
      GO TO 10
  900 CONTINUE
      CLOSE(3)
      END
