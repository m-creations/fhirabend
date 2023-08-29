CREATE SCHEMA r4;
--;;
CREATE TABLE r4."account" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."account" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."activitydefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."activitydefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."adverseevent" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."adverseevent" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."allergyintolerance" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."allergyintolerance" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."appointment" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."appointment" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."appointmentresponse" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."appointmentresponse" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."auditevent" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."auditevent" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."basic" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."basic" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."binary" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."binary" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."biologicallyderivedproduct" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."biologicallyderivedproduct" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."bodystructure" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."bodystructure" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."bundle" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."bundle" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."capabilitystatement" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."capabilitystatement" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."careplan" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."careplan" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."careteam" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."careteam" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."catalogentry" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."catalogentry" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."chargeitem" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."chargeitem" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."chargeitemdefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."chargeitemdefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."claim" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."claim" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."claimresponse" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."claimresponse" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."clinicalimpression" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."clinicalimpression" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."codesystem" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."codesystem" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."communication" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."communication" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."communicationrequest" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."communicationrequest" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."compartmentdefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."compartmentdefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."composition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."composition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."conceptmap" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."conceptmap" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."condition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."condition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."consent" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."consent" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."contract" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."contract" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."coverage" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."coverage" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."coverageeligibilityrequest" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."coverageeligibilityrequest" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."coverageeligibilityresponse" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."coverageeligibilityresponse" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."detectedissue" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."detectedissue" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."device" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."device" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."devicedefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."devicedefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."devicemetric" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."devicemetric" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."devicerequest" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."devicerequest" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."deviceusestatement" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."deviceusestatement" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."diagnosticreport" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."diagnosticreport" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."documentmanifest" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."documentmanifest" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."documentreference" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."documentreference" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."effectevidencesynthesis" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."effectevidencesynthesis" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."encounter" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."encounter" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."endpoint" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."endpoint" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."enrollmentrequest" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."enrollmentrequest" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."enrollmentresponse" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."enrollmentresponse" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."episodeofcare" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."episodeofcare" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."eventdefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."eventdefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."evidence" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."evidence" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."evidencevariable" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."evidencevariable" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."examplescenario" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."examplescenario" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."explanationofbenefit" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."explanationofbenefit" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."familymemberhistory" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."familymemberhistory" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."flag" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."flag" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."goal" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."goal" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."graphdefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."graphdefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."group" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."group" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."guidanceresponse" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."guidanceresponse" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."healthcareservice" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."healthcareservice" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."imagingstudy" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."imagingstudy" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."immunization" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."immunization" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."immunizationevaluation" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."immunizationevaluation" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."immunizationrecommendation" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."immunizationrecommendation" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."implementationguide" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."implementationguide" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."insuranceplan" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."insuranceplan" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."invoice" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."invoice" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."library" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."library" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."linkage" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."linkage" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."list" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."list" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."location" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."location" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."measure" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."measure" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."measurereport" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."measurereport" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."media" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."media" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medication" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medication" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicationadministration" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicationadministration" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicationdispense" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicationdispense" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicationknowledge" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicationknowledge" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicationrequest" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicationrequest" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicationstatement" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicationstatement" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicinalproduct" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicinalproduct" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicinalproductauthorization" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicinalproductauthorization" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicinalproductcontraindication" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicinalproductcontraindication" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicinalproductindication" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicinalproductindication" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicinalproductingredient" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicinalproductingredient" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicinalproductinteraction" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicinalproductinteraction" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicinalproductmanufactured" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicinalproductmanufactured" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicinalproductpackaged" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicinalproductpackaged" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicinalproductpharmaceutical" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicinalproductpharmaceutical" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."medicinalproductundesirableeffect" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."medicinalproductundesirableeffect" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."messagedefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."messagedefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."messageheader" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."messageheader" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."molecularsequence" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."molecularsequence" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."namingsystem" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."namingsystem" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."nutritionorder" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."nutritionorder" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."observation" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."observation" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."observationdefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."observationdefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."operationdefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."operationdefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."operationoutcome" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."operationoutcome" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."organization" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."organization" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."organizationaffiliation" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."organizationaffiliation" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."parameters" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."parameters" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."patient" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."patient" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."paymentnotice" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."paymentnotice" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."paymentreconciliation" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."paymentreconciliation" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."person" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."person" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."plandefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."plandefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."practitioner" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."practitioner" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."practitionerrole" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."practitionerrole" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."procedure" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."procedure" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."provenance" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."provenance" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."questionnaire" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."questionnaire" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."questionnaireresponse" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."questionnaireresponse" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."relatedperson" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."relatedperson" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."requestgroup" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."requestgroup" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."researchdefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."researchdefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."researchelementdefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."researchelementdefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."researchstudy" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."researchstudy" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."researchsubject" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."researchsubject" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."riskassessment" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."riskassessment" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."riskevidencesynthesis" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."riskevidencesynthesis" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."schedule" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."schedule" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."searchparameter" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."searchparameter" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."servicerequest" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."servicerequest" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."slot" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."slot" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."specimen" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."specimen" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."specimendefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."specimendefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."structuredefinition" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."structuredefinition" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."structuremap" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."structuremap" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."subscription" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."subscription" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."substance" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."substance" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."substancenucleicacid" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."substancenucleicacid" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."substancepolymer" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."substancepolymer" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."substanceprotein" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."substanceprotein" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."substancereferenceinformation" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."substancereferenceinformation" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."substancesourcematerial" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."substancesourcematerial" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."substancespecification" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."substancespecification" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."supplydelivery" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."supplydelivery" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."supplyrequest" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."supplyrequest" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."task" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."task" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."terminologycapabilities" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."terminologycapabilities" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."testreport" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."testreport" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."testscript" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."testscript" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."valueset" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."valueset" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."verificationresult" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."verificationresult" ALTER COLUMN j SET COMPRESSION lz4;
--;;
CREATE TABLE r4."visionprescription" (
    id uuid PRIMARY KEY,
    version int NOT NULL DEFAULT 1,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE r4."visionprescription" ALTER COLUMN j SET COMPRESSION lz4;
