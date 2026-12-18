
alter table "public"."exploreAsterismPreferences" drop constraint "exploreAsterismPreferences_imageSurveyDefault_fkey";

-- Could not auto-generate a down migration.
-- Please write an appropriate down migration for the SQL below:
-- alter table "public"."exploreAsterismPreferences" add column "imageSurveyDefault" text
--  null;

alter table "public"."exploreAsterismPreferences" drop constraint "exploreAsterismPreferences_imageSurvey_fkey";

-- Could not auto-generate a down migration.
-- Please write an appropriate down migration for the SQL below:
-- alter table "public"."exploreAsterismPreferences" add column "imageSurvey" text
--  null;

DELETE FROM "public"."exploreImageSurvey" WHERE "id" = 'TWOMASS';

DELETE FROM "public"."exploreImageSurvey" WHERE "id" = 'DSS';

DROP TABLE "public"."exploreImageSurvey";
