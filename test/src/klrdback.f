      PROGRAM KLRDBK
C-----------------------------------------------------------------------
C Check that KLREAD finds the calibration constants of an event whatever
C the order of the events is. The files of the tapes are not always in
C the order of time (e.g. JAD024/file009: the run 10258 after 12462).
C KLREAD has to read the calibration file again from its start when the
C time goes back, also in the first of the files.
C
C The run of the list of the bad lead glass channels (LGST, one list for
C nearly every run) and a check sum of all the constants are compared
C for dates in the order of time and back. The last four banks (VTXC,
C VTXR, VTXB, VTXF: the vertex chamber) are not in the sum: there are no
C records of them in bupdat0, so that those of a later event stay.
C
C usage: klrdback <bupdat0.b> <bupdat1.b>
C Exit code 0 if the constants depend on the date only.
C-----------------------------------------------------------------------
      IMPLICIT NONE
      INTEGER MBOS,NDATE
      PARAMETER (MBOS=80000,NDATE=7)
      INTEGER IW(MBOS)
      INTEGER*2 HW(MBOS*2)
      COMMON /BCS/ IW
      EQUIVALENCE (HW(1),IW(1))
      INTEGER IUNIT,JUNIT,NCALI,KUNITA,LUNITA
      COMMON /CIOUNI/ IUNIT,JUNIT,NCALI,KUNITA(10),LUNITA(10)
C The pointers to the 17 banks are the first words
      INTEGER ICAL(41860)
      INTEGER*2 HCAL(83720)
      COMMON /CALIBR/ ICAL
      EQUIVALENCE (HCAL(1),ICAL(1))
      INTEGER IBLN
      INTEGER IDAY(NDATE),IMON(NDATE),IYEAR(NDATE),ISAME(NDATE)
      INTEGER LRUN(NDATE),ISUM(NDATE)
      INTEGER I,J,NP,IER,IOS,NFAIL
      CHARACTER*256 FNAME
C Forward, back within the first file, forward to the second file, back
C within it, back to the first one. ISAME: the earlier equal date
      DATA IDAY  / 20, 20, 20, 17, 20, 17, 20/
      DATA IMON  /  3,  6,  3,  5,  9,  5,  3/
      DATA IYEAR /1982,1982,1982,1986,1986,1986,1982/
      DATA ISAME /  0,  0,  1,  0,  0,  4,  1/

      NCALI=2
      DO 10 I=1,2
        CALL GET_COMMAND_ARGUMENT(I,FNAME)
        LUNITA(I)=20+I
        OPEN(20+I,FILE=FNAME,STATUS='OLD',FORM='UNFORMATTED',IOSTAT=IOS)
        IF (IOS.NE.0) THEN
          WRITE(*,*) 'cannot open ',FNAME(1:LEN_TRIM(FNAME))
          STOP 2
        ENDIF
   10 CONTINUE
      CALL BINT(MBOS,MBOS/2,MBOS/8,0)
      CALL BCRE(NP,'HEAD',1,50,*900,IER)
      DO 20 J=1,100
        HW(NP*2+J)=0
   20 CONTINUE
C A run number of data (above 100)
      HW(NP*2+10)=10000
      NFAIL=0
      DO 40 I=1,NDATE
        HW(NP*2+6)=IDAY(I)
        HW(NP*2+7)=IMON(I)
        HW(NP*2+8)=IYEAR(I)
        CALL KLREAD
C LGBADC takes the run of the list from this place
        LRUN(I)=HCAL(2*ICAL(7)+6)
        ISUM(I)=0
        DO 30 J=101,39756
          ISUM(I)=IEOR(ISHFTC(ISUM(I),1),ICAL(J))
   30   CONTINUE
   40 CONTINUE
      DO 50 I=1,NDATE
        WRITE(*,'(A,I3,A,I3,A,I5,A,I6,A,Z9.8)') ' date',IDAY(I),'.',
     +    IMON(I),'.',IYEAR(I),'  LGST of run',LRUN(I),'  check sum',
     +    ISUM(I)
        IF (LRUN(I).LE.0) THEN
          WRITE(*,*) 'FAIL: no list of bad lead glass channels'
          NFAIL=NFAIL+1
        ENDIF
        IF (ISAME(I).GT.0) THEN
          IF (ISUM(I).NE.ISUM(ISAME(I))) THEN
            WRITE(*,*) 'FAIL: not the constants of the same date before'
            NFAIL=NFAIL+1
          ENDIF
        ENDIF
   50 CONTINUE
      IF (LRUN(1).EQ.LRUN(2) .OR. LRUN(4).EQ.LRUN(5)) THEN
        WRITE(*,*) 'FAIL: the same list for different dates'
        NFAIL=NFAIL+1
      ENDIF
      IF (NFAIL.GT.0) STOP 1
      WRITE(*,*) 'PASS: KLREAD finds the constants in any order'
      STOP
  900 WRITE(*,*) 'cannot create the bank HEAD',IER
      STOP 2
      END
