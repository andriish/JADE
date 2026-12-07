      PROGRAM ZE4VDATAINFO
C-----------------------------------------------------------------------
C The equivalent of jadedatainfo for the files of the JADE tapes that
C hold events in the compressed ZE4V format (bank ZE4V, no bank HEAD,
C e.g. JAD174/file006), read directly as FPACK with UNPJAD of fptobos.
C
C The words of the bank ZE4V (J. Olsson, fptobos/src/prize4v.f; written
C by ZE4VPK, jadesoft/src2016/zlib/ze4vpk.for):
C   word 7   run (upper half-word) and event number (lower half-word)
C   word 8   beam energy, GeV (REAL, converted by PRIZE4V)
C   word 29  date: not filled (a constant), so the events have no date
C The tracks and clusters are packed momenta; the raw data (HEAD, JETC,
C ALGL, ...) are not in the file, so it cannot be reconstructed again.
C
C Output as of jadedatainfo, so that manage_jade_data reads both:
C   RUNTAB run events Ebeam/GeV Ecm/GeV first_date last_date (dates 0)
C   RUNLEV run 0 0 0   (no processing stage)
C   FILELEVEL ZE4V 0 0 0
C   FILEFORMAT ZE4V
C
C usage: ze4vdatainfo <FPACK file> [<byte swapping: 0 or 1>]
C The byte swapping is as for jadedatainfo (by default on a little-endian
C host). Exit code 0 if at least one event with a bank ZE4V was read.
C-----------------------------------------------------------------------
      IMPLICIT NONE
      INTEGER MRUN
      PARAMETER (MRUN=30000)
      INTEGER IEVENT(525000)
      REAL REVENT(525000)
      COMMON /CEVENT/ IEVENT
      EQUIVALENCE (IEVENT(1),REVENT(1))
      INTEGER N2,KB(12000),KNOWNB,NAMEBA(500),NBFREQ(500),
     $        KFORM(8,500),NFORM(500),NBLMIN(500),NBLMAX(500),
     $        NBLAVE(500),NELMIN,NELMAX,NELAVE
      COMMON /CBANK/ N2,KB,KNOWNB,NAMEBA,NBFREQ,KFORM,NFORM,
     $               NBLMIN,NBLMAX,NBLAVE,NELMIN,NELMAX,NELAVE
      INTEGER KEYWD1,KEYWD2,KRUNNR,KRUNEV,IPZ
      COMMON /CUNPAF/ KEYWD1,KEYWD2,KRUNNR,KRUNEV
      COMMON /CBUGGY/ IPZ
      CHARACTER*4 CHASCI
      INTEGER NRUN, IRUNS(MRUN), NEVR(MRUN)
      DOUBLE PRECISION EBS(MRUN), ESUM
      INTEGER IBYTSW, IOS, NEVT, NLOST, IRUN, I, J, LB, IPOS, IUNPFL
      INTEGER IZ
      REAL EB
      CHARACTER*256 FNAME
      CHARACTER*16 CSWAP

      CALL GET_COMMAND_ARGUMENT(1,FNAME)
      IF (FNAME.EQ.' ') THEN
        WRITE(*,*) 'usage: ze4vdatainfo <FPACK file> ',
     $     '[<byte swapping: 0 or 1>]'
        STOP 2
      ENDIF
      IPZ=0
      OPEN(UNIT=1,FILE=FNAME,STATUS='OLD',ACCESS='DIRECT',RECL=27720,
     $     FORM='UNFORMATTED',IOSTAT=IOS)
      IF (IOS.NE.0) THEN
        WRITE(*,*) 'ze4vdatainfo: cannot open ',FNAME(1:LEN_TRIM(FNAME))
        STOP 2
      ENDIF
      IBYTSW=0
      IF (TRANSFER(1,1_1).EQ.1_1) IBYTSW=1
      CALL GET_COMMAND_ARGUMENT(2,CSWAP)
      IF (CSWAP.NE.' ') THEN
        READ(CSWAP,*,IOSTAT=IOS) IBYTSW
        IF (IOS.NE.0 .OR. (IBYTSW.NE.0 .AND. IBYTSW.NE.1)) THEN
          WRITE(*,*) 'ze4vdatainfo: the byte swapping flag must be ',
     $       '0 or 1'
          STOP 2
        ENDIF
      ENDIF
      NRUN=0
      NEVT=0
      NLOST=0
      ESUM=0.D0
   10 CONTINUE
      CALL UNPJAD(IUNPFL,IBYTSW,1000000,0,0,0)
      IF (IUNPFL.EQ.-1) GO TO 900
      DO 15 LB=1,N2-1
        IPOS=KB(LB)
        IF (CHASCI(IEVENT(IPOS+1)).NE.'ZE4V') GO TO 15
        IZ=IPOS+4
C run: the upper half-word of word 7 (as TWOIN1)
        IRUN=IAND(ISHFT(IEVENT(IZ+7),-16),65535)
        EB=REVENT(IZ+8)
        NEVT=NEVT+1
        ESUM=ESUM+EB
        DO 20 I=1,NRUN
          IF (IRUNS(I).EQ.IRUN) THEN
            NEVR(I)=NEVR(I)+1
            EBS(I)=EBS(I)+EB
            GO TO 15
          ENDIF
   20   CONTINUE
        IF (NRUN.LT.MRUN) THEN
          NRUN=NRUN+1
          IRUNS(NRUN)=IRUN
          NEVR(NRUN)=1
          EBS(NRUN)=EB
        ELSE
          NLOST=NLOST+1
          IF (NLOST.EQ.1) WRITE(*,*) 'ze4vdatainfo WARNING: more than ',
     $       MRUN,' runs, events of the further runs are not counted'
        ENDIF
   15 CONTINUE
      GO TO 10
  900 CONTINUE
      CLOSE(1)
      WRITE(*,'(A,I8)') ' events with bank ZE4V:  ',NEVT
      WRITE(*,'(A,I8)') ' number of runs:         ',NRUN
      WRITE(*,'(A)') 'RUNTAB run events Ebeam/GeV E_cm/GeV dmin dmax'
      DO 30 J=1,NRUN
        WRITE(*,'(A,I9,I10,2F12.3,2I10)') 'RUNTAB',IRUNS(J),NEVR(J),
     +    EBS(J)/NEVR(J),2.*EBS(J)/NEVR(J),0,0
   30 CONTINUE
      DO 35 J=1,NRUN
        WRITE(*,'(A,I9,3I10)') 'RUNLEV',IRUNS(J),0,0,0
   35 CONTINUE
      IF (NEVT.GT.0) THEN
        WRITE(*,'(A,3I10)') 'FILELEVEL ZE4V',0,0,0
        WRITE(*,'(A)') 'FILEFORMAT ZE4V'
        WRITE(*,'(A,F8.3,A)') ' mean CM energy: ',
     +    2.*ESUM/NEVT,' GeV'
      ELSE
        WRITE(*,*) 'FAIL: no event with the bank ZE4V'
        STOP 1
      ENDIF
      END
