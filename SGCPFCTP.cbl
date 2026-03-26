      $set dir($PROJ_DIRECTIVES/SQL.dir)
      $set dir($PROJ_DIRECTIVES/Default1.dir)
       IDENTIFICATION DIVISION.
       PROGRAM-ID.                     SGCPFCTP.                         <--PGID
      *==========================================================
      *REMARKS.
      *
      * REFORMAT/UPDATE FOR POTCPTP - CTP
      *
      *================= AMENDMENT HISTORY ======================
      *
      *  24/11/09 IEXG - NEW, CLONED FROM SGCPFCMP
      *
R12180*  23/09/14 MDZR - PR 1252 CTP RTI
      *
R26015*  24/05/18 UJYP - PROJECT 1335 NSW SCHEME REFORM STREAMS 3 AND 4.
      *                  ADD TAXI-OPT-IN-CODE.
      *
R24176*  17/07/18 ICYJ   PROJECT 1335 NSW SCHEME REFORM STREAM 3 - GSP
R24176*                  ADD NEW FIELDS
R24176*
R29046*  07/03/19 UJYP - PROJECT 1335 NSW SCHEME REFORM - SEASONAL
      *                  REGISTRATION. ADD NEW FIELD RMS-REGO-TYP.
      *
S40934*  09/03/22 IKYT   1541-WEBCTP remediation
S40934*                  Add Rating Code field
      *
S71022*  28/07/22  IJHR  P1557-NSW CTP Demerit Point Interface changes.
      *
D22411*  02/03/23  LPXR  IR20220802-741-04                             *
      *                  INC-9642 - NSW CTP: eGreen/NSW CTP payments   *
      *                  remediation      
      *==========================================================
       ENVIRONMENT DIVISION.
      /
       DATA DIVISION.
       WORKING-STORAGE SECTION.
      ****************************************************************** <--INIT
      * PROGRAM SPECIFIC WORKING STORAGE.
      ****************************************************************** <--INIT
                                                                         <--INIT
       01  WSAA-PROGRAM-WS.
           03  WSAA-SUBR                   PIC X(08) VALUE 'SGCPFCTP'.

           03  WSAA-RECORD-CODE            PIC X(02) VALUE SPACES.
               88  WSAA-RECORD-CODE-VALID            VALUE '91'.

           03  WSAA-HOLDING-TABLE          PIC X(10) VALUE 'CPTP'.
      /
      ****************************************************************** <--INIT
      * COMMON WORKING STORAGE.
      ****************************************************************** <--INIT

           COPY CPFWS.

           COPY CPIN91.                                                     COPY
      /
           EXEC SQL INCLUDE CPTP   END-EXEC.                             <--INCL
           EXEC SQL INCLUDE SQLCA END-EXEC.                              <---DB2
      /
      ******************************************************************
      * COMMON LINKAGE SECTION, PROCEDURE DIVISION, 000-MAINLINE,
      * INITIALISATION & SUBROUTINE CALLS.
      ******************************************************************

           EXEC SQL INCLUDE CPFLINKP END-EXEC.
      /                                                                  <--INIT
       100-INITIALISE SECTION.                                           <--INIT
      ****************************************************************** <--INIT
      * INITIALISE WORKING STORAGE.                                    * <--INIT
      ****************************************************************** <--INIT
       100-START.                                                        <--INIT

           INITIALIZE CPTP-RECORD-AREA.


       100-EXIT.
           EXIT.
      /
       200-FORMAT-REC SECTION.                                           <---DB2
      ****************************************************************** <--INIT
      *    FORMAT CTP RISK DETAILS                                     * <--INIT
      ****************************************************************** <--INIT
       200-START.                                                        <---DB2
                                                                         <---DB2
           MOVE FLINK-FILE-SEQUENCE       TO CPTP-FILE-SEQUENCE.
           MOVE FLINK-SOURCE-ID           TO CPTP-SOURCE-ID.

           MOVE FINPUT-RISK-TRANSACTION-NO
                                          TO CPTP-TRANSACTION-NO.
           MOVE FINPUT-RISK-TRANSACTION-TYPE
                                          TO CPTP-TRANSACTION-TYPE.
           MOVE FINPUT-RISK-RISK-CLASS    TO CPTP-RISK-CLASS.
           MOVE FINPUT-RISK-RISK-ID-NO    TO CPTP-CONNECTPLUS-PRODID.
           MOVE SPACES                    TO CPTP-POLISY-RISK-NO.
           MOVE FINPUT-RISK-COVER-NUMBER  TO CPTP-COVER-NO.

           MOVE CPIN-91-OWNER             TO CPTP-OWNER.
           MOVE CPIN-91-CERT-NO           TO CPTP-CERT-NO.
           MOVE CPIN-91-CTRL-DGT          TO CPTP-CTRL-DGT.
           MOVE CPIN-91-FLEET             TO CPTP-FLEET.
           MOVE CPIN-91-REGO-STAT         TO CPTP-REGO-STAT.
           MOVE CPIN-91-RTA-ID            TO CPTP-RTA-ID.
           MOVE CPIN-91-RATE-IND          TO CPTP-RATE-IND.
           MOVE CPIN-91-USAGE-TYP         TO CPTP-USAGE-TYP.
           MOVE CPIN-91-INS-CODE          TO CPTP-INS-CODE.

           SET  FVAL-PROCESS-NUMERIC     TO TRUE.
           MOVE 'CPIN-91-PREM-INCR'      TO FVAL-INPUT-NAME.
           MOVE CPIN-91-PREM-INCR        TO FVAL-INPUT-VALUE.
           MOVE LENGTH OF CPIN-91-PREM-INCR
                                         TO FVAL-INPUT-LENGTH.
           MOVE 1                        TO FVAL-INPUT-DECIMAL.
           PERFORM VALIDATE-INPUT-FIELD.
           MOVE FVAL-OUT-NUMERIC         TO CPTP-PREM-INCR.

           SET  FVAL-PROCESS-NUMERIC     TO TRUE.
           MOVE 'CPIN-91-PREM-DECR'      TO FVAL-INPUT-NAME.
           MOVE CPIN-91-PREM-DECR        TO FVAL-INPUT-VALUE.
           MOVE LENGTH OF CPIN-91-PREM-DECR
                                         TO FVAL-INPUT-LENGTH.
           MOVE 1                        TO FVAL-INPUT-DECIMAL.
           PERFORM VALIDATE-INPUT-FIELD.
           MOVE FVAL-OUT-NUMERIC         TO CPTP-PREM-DECR.

           SET FVAL-PROCESS-DATE         TO TRUE.
           MOVE 'CPIN-91-DOB-DATE'       TO FVAL-INPUT-NAME.
           MOVE CPIN-91-DOB-DATE         TO FVAL-INPUT-VALUE.
           PERFORM VALIDATE-INPUT-FIELD.
           MOVE FVAL-OUT-DATE            TO CPTP-DOB.

           MOVE CPIN-91-CAMPAIGN-NO      TO CPTP-CAMPAIGN-NO.
           MOVE CPIN-91-ORIG-REG         TO CPTP-ORIG-REG.

           SET FVAL-PROCESS-DATE         TO TRUE.
           MOVE 'CPIN-91-YOUNGEST-DOB'   TO FVAL-INPUT-NAME.
           MOVE CPIN-91-YOUNGEST-DOB     TO FVAL-INPUT-VALUE.
           PERFORM VALIDATE-INPUT-FIELD.
           MOVE FVAL-OUT-DATE            TO CPTP-YOUNGEST-DOB.

           MOVE CPIN-91-MOVE-VIOLAT-IND  TO CPTP-MOVE-VIOLAT-IND.
           MOVE CPIN-91-AT-FAULT-CLM-IND TO CPTP-AT-FAULT-CLM-IND.
           MOVE CPIN-91-IRS-IND          TO CPTP-IRS-IND.
           MOVE CPIN-91-ORIG-OWNER-IND   TO CPTP-ORIG-OWNER-IND.
           MOVE CPIN-91-RATE-CHART       TO CPTP-RATE-CHART.
           MOVE CPIN-91-DLR-IN-STOCK     TO CPTP-DLR-IN-STOCK.
           MOVE CPIN-91-REG-USAGE        TO CPTP-REG-USAGE.
           MOVE CPIN-91-RTA-USE          TO CPTP-RTA-USE.
           MOVE CPIN-91-VIN-FLAG         TO CPTP-VIN-FLAG.
           MOVE CPIN-91-RTA-CUST-ID      TO CPTP-RTA-CUST-ID.
           MOVE CPIN-91-COURTESY-NAME    TO CPTP-COURTESY-NAME.
R12180     MOVE CPIN-91-LICENCE-NO       TO CPTP-LICENCE-NO
R12180     MOVE CPIN-91-PHOTO-CARD-NO    TO CPTP-PHOTO-CARD-NO
R12180     MOVE CPIN-91-RMS-OVERRIDE-IND TO CPTP-RMS-OVERRIDE-IND
R26015     MOVE CPIN-91-TAXI-OPT-IN-CODE TO CPTP-TAXI-OPT-IN-CODE.

R24176     SET FVAL-PROCESS-NUMERIC      TO TRUE.
R24176     MOVE 'CPIN-91-MILEAGE'        TO FVAL-INPUT-NAME.
R24176     MOVE CPIN-91-MILEAGE          TO FVAL-INPUT-VALUE.
R24176     MOVE LENGTH OF CPIN-91-MILEAGE
R24176                                   TO FVAL-INPUT-LENGTH.
R24176     PERFORM VALIDATE-INPUT-FIELD.
R24176     MOVE FVAL-OUT-NUMERIC         TO CPTP-MILEAGE.
R24176
R24176     SET FVAL-PROCESS-NUMERIC      TO TRUE.
R24176     MOVE 'CPIN-91-YR-LICENCE'     TO FVAL-INPUT-NAME.
R24176     MOVE CPIN-91-YR-LICENCE       TO FVAL-INPUT-VALUE.
R24176     MOVE LENGTH OF CPIN-91-YR-LICENCE
R24176                                   TO FVAL-INPUT-LENGTH.
R24176     PERFORM VALIDATE-INPUT-FIELD.
R24176     MOVE FVAL-OUT-NUMERIC         TO CPTP-YR-LICENCE.
R24176
R24176     MOVE CPIN-91-YOUNG-GENDER     TO CPTP-YOUNGEST-GENDER.
R24176     MOVE CPIN-91-AT-FAULT-IND     TO CPTP-AT-FAULT-IND.
R24176     MOVE CPIN-91-LIC-CANC-SUSP    TO CPTP-LIC-CANC-SUSP.
R24176     MOVE CPIN-91-OTHER-INSURANCE  TO CPTP-OTHER-INSURANCE.
R24176     MOVE CPIN-91-MOTOR-INS-DUE    TO CPTP-MOTOR-INS-DUE.
R24176     MOVE CPIN-91-RMS-CUST-TYP     TO CPTP-RMS-CUST-TYP.
R24176     MOVE CPIN-91-INSURER-CODE     TO CPTP-INSURER-CODE.

           SET FVAL-PROCESS-DATE         TO TRUE.
           MOVE 'CPIN-91-REG-END-DATE'   TO FVAL-INPUT-NAME.
           MOVE CPIN-91-REG-END-DATE     TO FVAL-INPUT-VALUE.
           PERFORM VALIDATE-INPUT-FIELD.
           MOVE FVAL-OUT-DATE            TO CPTP-REG-END-DATE.

           SET  FVAL-PROCESS-NUMERIC      TO TRUE.
           MOVE 'CPIN-91-REG-DURATION'    TO FVAL-INPUT-NAME.
           MOVE CPIN-91-REG-DURATION      TO FVAL-INPUT-VALUE.
           MOVE LENGTH OF CPIN-91-REG-DURATION
                                          TO FVAL-INPUT-LENGTH.
           PERFORM VALIDATE-INPUT-FIELD.
           MOVE FVAL-OUT-NUMERIC          TO CPTP-REG-DURATION.
R29046
R29046     MOVE CPIN-91-RMS-REGO-TYP      TO CPTP-RMS-REGO-TYP.
S40934     MOVE CPIN-91-RATING-CODE       TO CPTP-RATING-CODE.
S71022     MOVE CPIN-91-DEMERIT-CONSENT   TO CPTP-DEMERIT-CONSENT.  
S71022     MOVE CPIN-91-REGISTERED-OWNER  TO CPTP-REGISTERED-OWNER.     
S71022     MOVE CPIN-91-LICENCE-SURNAME   TO CPTP-LICENCE-SURNAME.
D22411     MOVE CPIN-91-EGREEN-SENT       TO CPTP-EGREEN-SENT.
D22411     MOVE CPIN-91-RMS-TRANS-ID      TO CPTP-RMS-TRANS-ID.


       200-EXIT.                                                         <---DB2
           EXIT.                                                         <---DB2
      /                                                                  <---DB2
       300-INSERT-REC SECTION.                                           <---DB2
      ****************************************************************** <--INIT
      *    INSERT RECORD INTO DB VIEW POVCPTP.                         * <--INIT
      ****************************************************************** <--INIT
       300-START.                                                        <---DB2

           EXEC SQL
               INSERT INTO POVCPTP
                  (SOURCE_ID
                  ,FILE_SEQUENCE
                  ,TRANSACTION_NO
                  ,TIMESTAMP_UPDATED
                  ,TRANSACTION_TYPE
                  ,RISK_CLASS
                  ,CONNECTPLUS_PRODID
                  ,POLISY_RISK_NO
                  ,COVER_NO
                  ,OWNER
                  ,CERT_NO
                  ,CTRL_DGT
                  ,FLEET
                  ,REGO_STAT
                  ,RTA_ID
                  ,RATE_IND
                  ,USAGE_TYP
                  ,INS_CODE
                  ,PREM_INCR
                  ,PREM_DECR
                  ,DOB
                  ,CAMPAIGN_NO
                  ,ORIG_REG
                  ,YOUNGEST_DOB
                  ,MOVE_VIOLATION_IND
                  ,AT_FAULT_CLM_IND
                  ,IRS_IND
                  ,ORIG_OWNER_IND
                  ,RATE_CHART
                  ,DLR_IN_STOCK
                  ,REG_USAGE
                  ,RTA_USE
                  ,VIN_FLAG
                  ,RTA_CUST_ID
                  ,COURTESY_NAME
                  ,REG_END_DATE
                  ,REG_DURATION
R12180            ,LICENCE_NO
R12180            ,PHOTO_CARD_NO
R12180            ,RMS_OVERRIDE_IND
R26015            ,TAXI_OPT_IN_CODE
R24176            ,MILEAGE
R24176            ,YR_LICENCE
R24176            ,YOUNGEST_GENDER
R24176            ,AT_FAULT_IND
R24176            ,LIC_CANC_SUSP
R24176            ,OTHER_INSURANCE
R24176            ,MOTOR_INS_DUE
R24176            ,RMS_CUST_TYP
R24176            ,INSURER_CODE
R29046            ,RMS_REGO_TYP
S40934            ,RATING_CODE
S71022            ,DEMERIT_CONSENT
S71022            ,REGISTERED_OWNER
S71022            ,LICENCE_SURNAME
D22411            ,EGREEN_SENT
D22411            ,RMS_TRANS_ID
                  )
              VALUES
                 (:CPTP-SOURCE-ID
                 ,:CPTP-FILE-SEQUENCE
                 ,:CPTP-TRANSACTION-NO
                  ,CURRENT TIMESTAMP
                 ,:CPTP-TRANSACTION-TYPE
                 ,:CPTP-RISK-CLASS
                 ,:CPTP-CONNECTPLUS-PRODID
                 ,:CPTP-POLISY-RISK-NO
                 ,:CPTP-COVER-NO
                 ,:CPTP-OWNER
                 ,:CPTP-CERT-NO
                 ,:CPTP-CTRL-DGT
                 ,:CPTP-FLEET
                 ,:CPTP-REGO-STAT
                 ,:CPTP-RTA-ID
                 ,:CPTP-RATE-IND
                 ,:CPTP-USAGE-TYP
                 ,:CPTP-INS-CODE
                 ,:CPTP-PREM-INCR
                 ,:CPTP-PREM-DECR
                 ,:CPTP-DOB
                 ,:CPTP-CAMPAIGN-NO
                 ,:CPTP-ORIG-REG
                 ,:CPTP-YOUNGEST-DOB
                 ,:CPTP-MOVE-VIOLAT-IND
                 ,:CPTP-AT-FAULT-CLM-IND
                 ,:CPTP-IRS-IND
                 ,:CPTP-ORIG-OWNER-IND
                 ,:CPTP-RATE-CHART
                 ,:CPTP-DLR-IN-STOCK
                 ,:CPTP-REG-USAGE
                 ,:CPTP-RTA-USE
                 ,:CPTP-VIN-FLAG
                 ,:CPTP-RTA-CUST-ID
                 ,:CPTP-COURTESY-NAME
                 ,:CPTP-REG-END-DATE
                 ,:CPTP-REG-DURATION
R12180           ,:CPTP-LICENCE-NO
R12180           ,:CPTP-PHOTO-CARD-NO
R12180           ,:CPTP-RMS-OVERRIDE-IND
R26015           ,:CPTP-TAXI-OPT-IN-CODE
R24176           ,:CPTP-MILEAGE
R24176           ,:CPTP-YR-LICENCE
R24176           ,:CPTP-YOUNGEST-GENDER
R24176           ,:CPTP-AT-FAULT-IND
R24176           ,:CPTP-LIC-CANC-SUSP
R24176           ,:CPTP-OTHER-INSURANCE
R24176           ,:CPTP-MOTOR-INS-DUE
R24176           ,:CPTP-RMS-CUST-TYP
R24176           ,:CPTP-INSURER-CODE
R29046           ,:CPTP-RMS-REGO-TYP
S40934           ,:CPTP-RATING-CODE
S71022           ,:CPTP-DEMERIT-CONSENT
S71022           ,:CPTP-REGISTERED-OWNER
S71022           ,:CPTP-LICENCE-SURNAME
D22411           ,:CPTP-EGREEN-SENT
D22411           ,:CPTP-RMS-TRANS-ID  
                 )

           END-EXEC.

           IF SQLCODE NOT = 0
               MOVE CPTP-PRIMARY-KEY      TO DB2-KEY
               PERFORM DB2-ERROR
           END-IF.

       300-EXIT.                                                         <---DB2
           EXIT.
