      PROGRAM JADEDATAINFO
C-----------------------------------------------------------------------
C Prints the run numbers, the numbers of events, the centre-of-mass
C energy and the range of the dates of the events of every run of an
C archived raw data file in the FPACK format (e.g. the files of the JADE
C tapes), reading the FPACK file directly with the unpacking routine
C UNPJAD of fptobos (no BOS file is needed).
C
C UNPJAD puts each event into the buffer /CEVENT/ and the pointers to
C its banks into /CBANK/ (KB). The run, the event number and the beam
C energy (MeV) are the half-words 10, 11 and 29 of the data of the bank
C HEAD, the date (day, month, year) the half-words 6-8 (5, 8, 7 in the
C other order). The order of the two half-words of a word is found from
C the beam energy (500-30000 MeV), as in jtuple/src/jtevnt.F: if
C half-word 29 is not a plausible beam energy, the neighbouring
C half-words are used.
C
C The words of the FPACK files are big-endian. UNPJAD swaps the bytes of
C the words if its flag IBYTSW is 1; by default this is done on a
C little-endian host only (the byte order of the host is found at run
C time). The second argument sets the flag (0: no swapping, 1: swapping)
C for files in another byte order.
C
C The table of the runs has one line per run, in the format
C   RUNTAB run events Ebeam/GeV Ecm/GeV first_date last_date
C (dates as YYYYMMDD), which the tools of datacatalog/ read.
C
C The processing stage of every event is found from the file itself:
C   0 (RAW)     activity flag (half-word 27 of HEAD) is 0 and the bank
C               PATR is absent: the event was not reconstructed
C   1 (REDUC1)  the flag is not 0 or the bank PATR is present (set by
C               the first reduction step with the pattern recognition),
C               and the bank LGCL is absent
C   2 (REDUC2)  the bank LGCL (lead glass clusters) is present, as for
C               the output of the second reduction step
C The stages are inferred from the banks, not read from a label.
C The lines
C   RUNLEV run n_raw n_reduc1 n_reduc2
C give the numbers of events of the runs in the three stages, and
C   FILELEVEL label n_raw n_reduc1 n_reduc2
C the stages found in the file, over all events with a bank HEAD. The
C label names the stages that occur, joined by "+", in the order RAW,
C REDUC1, REDUC2: RAW, REDUC1, REDUC2, RAW+REDUC1, RAW+REDUC2,
C REDUC1+REDUC2 or RAW+REDUC1+REDUC2 (NONE if there is no event).
C
C With the third argument "events" it also prints, for every event with
C a bank HEAD, a line
C   EVENT run event_number flag stage
C and, for every bank of the event except HEAD, a line
C   EVBANK run event_number name nr n_words checksum
C (nr: the number of the bank, the checksum of its words), to compare
C the same events in files of different stages (test/raw_compare.sh).
C
C usage: jadedatainfo <FPACK file> [<byte swapping: 0 or 1> [events]]
C Exit code 0 if at least one event was read.
C-----------------------------------------------------------------------
      IMPLICIT NONE
      INTEGER MRUN
      PARAMETER (MRUN=30000)
      INTEGER IEVENT(525000)
      INTEGER*2 HEV(1050000)
      COMMON /CEVENT/ IEVENT
      EQUIVALENCE (IEVENT(1),HEV(1))
      INTEGER N2,KB(12000),KNOWNB,NAMEBA(500),NBFREQ(500),
     $        KFORM(8,500),NFORM(500),NBLMIN(500),NBLMAX(500),
     $        NBLAVE(500),NELMIN,NELMAX,NELAVE
      COMMON /CBANK/ N2,KB,KNOWNB,NAMEBA,NBFREQ,KFORM,NFORM,
     $               NBLMIN,NBLMAX,NBLAVE,NELMIN,NELMAX,NELAVE
      INTEGER KEYWD1,KEYWD2,KRUNNR,KRUNEV,IPZ
      COMMON /CUNPAF/ KEYWD1,KEYWD2,KRUNNR,KRUNEV
      COMMON /CBUGGY/ IPZ
      CHARACTER*4 CHASCI
      INTEGER NRUN, IRUNS(MRUN), NEVR(MRUN), IMEV(MRUN)
      INTEGER IDMIN(MRUN), IDMAX(MRUN), IDATE, IY, IM, ID
      INTEGER IBYTSW
      INTEGER IOS, NEVT, IRUN, IBM, I, J, LB, IPOS, IUNPFL, IHEAD
      INTEGER NHEAD, NLOST
      INTEGER ILEV, IFLAG, IPATR, ILGCL, NLV(0:2,MRUN), NLVF(0:2)
      CHARACTER*4 BNAME
      CHARACTER*20 CLEV
      CHARACTER*256 FNAME
      CHARACTER*16 CSWAP
      CHARACTER*16 CEVTS
      INTEGER JEV, IEVN, IW1, NW, KNR
      INTEGER*8 ICHK
      DOUBLE PRECISION ESUM

      CALL GET_COMMAND_ARGUMENT(1,FNAME)
      IF (FNAME.EQ.' ') THEN
        WRITE(*,*) 'usage: jadedatainfo <FPACK file> ',
     $     '[<byte swapping: 0 or 1>]'
        STOP 2
      ENDIF
      IPZ=0
      OPEN(UNIT=1,FILE=FNAME,STATUS='OLD',ACCESS='DIRECT',RECL=27720,
     $     FORM='UNFORMATTED',IOSTAT=IOS)
      IF (IOS.NE.0) THEN
        WRITE(*,*) 'jadedatainfo: cannot open ',FNAME(1:LEN_TRIM(FNAME))
        STOP 2
      ENDIF
C Byte swapping of the words of the FPACK file (big-endian): by default
C on a little-endian host only (the first byte in memory of the integer 1
C is 1 on a little-endian host), or as given by the second argument
      IBYTSW=0
      IF (TRANSFER(1,1_1).EQ.1_1) IBYTSW=1
      CALL GET_COMMAND_ARGUMENT(2,CSWAP)
      IF (CSWAP.NE.' ') THEN
        READ(CSWAP,*,IOSTAT=IOS) IBYTSW
        IF (IOS.NE.0 .OR. (IBYTSW.NE.0 .AND. IBYTSW.NE.1)) THEN
          WRITE(*,*) 'jadedatainfo: the byte swapping flag must be ',
     $       '0 or 1'
          STOP 2
        ENDIF
      ENDIF
      JEV=0
      CALL GET_COMMAND_ARGUMENT(3,CEVTS)
      IF (CEVTS.EQ.'events') JEV=1
      NRUN=0
      NLOST=0
      NEVT=0
      ESUM=0.D0
      NLVF(0)=0
      NLVF(1)=0
      NLVF(2)=0
   10 CONTINUE
      CALL UNPJAD(IUNPFL,IBYTSW,1000000,0,0,0)
      IF (IUNPFL.EQ.-1) GO TO 900
C Find the bank HEAD of the event, and note if the banks PATR and LGCL
C are present
      IHEAD=0
      IPATR=0
      ILGCL=0
      DO 15 LB=1,N2-1
        IPOS=KB(LB)
        BNAME=CHASCI(IEVENT(IPOS+1))
        IF (BNAME.EQ.'HEAD') THEN
          IHEAD=IPOS+4
        ELSEIF (BNAME.EQ.'PATR') THEN
          IPATR=1
        ELSEIF (BNAME.EQ.'LGCL') THEN
          ILGCL=1
        ENDIF
   15 CONTINUE
      IF (IHEAD.EQ.0) GO TO 10
      IF (HEV(2*IHEAD+29).GE.500 .AND. HEV(2*IHEAD+29).LE.30000) THEN
        IRUN=HEV(2*IHEAD+10)
        IBM=HEV(2*IHEAD+29)
        ID=HEV(2*IHEAD+6)
        IM=HEV(2*IHEAD+7)
        IY=HEV(2*IHEAD+8)
        IFLAG=HEV(2*IHEAD+27)
      ELSE
        IRUN=HEV(2*IHEAD+9)
        IBM=HEV(2*IHEAD+30)
        ID=HEV(2*IHEAD+5)
        IM=HEV(2*IHEAD+8)
        IY=HEV(2*IHEAD+7)
        IFLAG=HEV(2*IHEAD+28)
      ENDIF
C The processing stage of the event
      ILEV=0
      IF (IFLAG.NE.0 .OR. IPATR.NE.0) ILEV=1
      IF (ILGCL.NE.0) ILEV=2
      NLVF(ILEV)=NLVF(ILEV)+1
      IF (JEV.EQ.1) THEN
        IF (HEV(2*IHEAD+29).GE.500 .AND. HEV(2*IHEAD+29).LE.30000) THEN
          IEVN=HEV(2*IHEAD+11)
        ELSE
          IEVN=HEV(2*IHEAD+12)
        ENDIF
        WRITE(*,'(A,I8,I8,I4,I3)') 'EVENT',IRUN,IEVN,IFLAG,ILEV
        DO 18 LB=1,N2-1
          IPOS=KB(LB)
          BNAME=CHASCI(IEVENT(IPOS+1))
          IF (BNAME.EQ.'HEAD') GO TO 18
          NW=KB(LB+1)-IPOS-4
          KNR=IEVENT(IPOS+2)
          ICHK=0
          DO 17 IW1=IPOS+5,IPOS+4+NW
            ICHK=MOD(ICHK*31+IAND(INT(IEVENT(IW1),8),4294967295_8),
     $               2147483647_8)
   17     CONTINUE
          WRITE(*,'(A,I8,I8,1X,A,I4,I8,I12)') 'EVBANK',IRUN,IEVN,
     $      BNAME,KNR,NW,ICHK
   18   CONTINUE
      ENDIF
      IF (IY.GT.0 .AND. IY.LT.100) IY=IY+1900
      IDATE=IY*10000+IM*100+ID
      NEVT=NEVT+1
      ESUM=ESUM+IBM
      DO 20 I=1,NRUN
        IF (IRUNS(I).EQ.IRUN) THEN
          NEVR(I)=NEVR(I)+1
          IMEV(I)=IMEV(I)+IBM
          IDMIN(I)=MIN(IDMIN(I),IDATE)
          IDMAX(I)=MAX(IDMAX(I),IDATE)
          NLV(ILEV,I)=NLV(ILEV,I)+1
          GO TO 10
        ENDIF
   20 CONTINUE
      IF (NRUN.LT.MRUN) THEN
        NRUN=NRUN+1
        IRUNS(NRUN)=IRUN
        NEVR(NRUN)=1
        IMEV(NRUN)=IBM
        IDMIN(NRUN)=IDATE
        IDMAX(NRUN)=IDATE
        NLV(0,NRUN)=0
        NLV(1,NRUN)=0
        NLV(2,NRUN)=0
        NLV(ILEV,NRUN)=1
      ELSE
        NLOST=NLOST+1
        IF (NLOST.EQ.1) WRITE(*,*) 'jadedatainfo WARNING: more than ',
     $     MRUN,' runs, events of the further runs are not counted'
      ENDIF
      GO TO 10
  900 CONTINUE
      CLOSE(1)
      WRITE(*,'(A,I8)') ' events with bank HEAD:  ',NEVT
      WRITE(*,'(A,I8)') ' number of runs:         ',NRUN
      WRITE(*,'(A)') 'RUNTAB run events Ebeam/GeV E_cm/GeV dmin dmax'
      DO 30 J=1,NRUN
        WRITE(*,'(A,I9,I10,2F12.3,2I10)') 'RUNTAB',IRUNS(J),NEVR(J),
     +    IMEV(J)/1000./NEVR(J),2.*IMEV(J)/1000./NEVR(J),
     +    IDMIN(J),IDMAX(J)
   30 CONTINUE
      DO 35 J=1,NRUN
        WRITE(*,'(A,I9,3I10)') 'RUNLEV',IRUNS(J),NLV(0,J),NLV(1,J),
     +    NLV(2,J)
   35 CONTINUE
C The stages that occur, joined by "+"
      CLEV=' '
      IF (NLVF(0).GT.0) CLEV='RAW'
      IF (NLVF(1).GT.0) THEN
        IF (CLEV.EQ.' ') THEN
          CLEV='REDUC1'
        ELSE
          CLEV=CLEV(1:LEN_TRIM(CLEV))//'+REDUC1'
        ENDIF
      ENDIF
      IF (NLVF(2).GT.0) THEN
        IF (CLEV.EQ.' ') THEN
          CLEV='REDUC2'
        ELSE
          CLEV=CLEV(1:LEN_TRIM(CLEV))//'+REDUC2'
        ENDIF
      ENDIF
      IF (NEVT.EQ.0) CLEV='NONE'
      WRITE(*,'(A,A,3I10)') 'FILELEVEL ',CLEV(1:LEN_TRIM(CLEV)),
     +  NLVF(0),NLVF(1),NLVF(2)
      IF (NEVT.GT.0) THEN
        WRITE(*,'(A,F8.3,A)') ' mean CM energy: ',
     +    2.*ESUM/1000./NEVT,' GeV'
      ELSE
        WRITE(*,*) 'FAIL: no event with the bank HEAD'
        STOP 1
      ENDIF
      END
