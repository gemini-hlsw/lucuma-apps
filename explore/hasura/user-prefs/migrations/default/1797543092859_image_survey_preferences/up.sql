
CREATE TABLE "public"."exploreImageSurvey" ("id" text NOT NULL, PRIMARY KEY ("id") , UNIQUE ("id"));

INSERT INTO "public"."exploreImageSurvey"("id") VALUES (E'DSS');

INSERT INTO "public"."exploreImageSurvey"("id") VALUES (E'TWOMASS');

alter table "public"."exploreAsterismPreferences" add column "imageSurvey" text
 null;

alter table "public"."exploreAsterismPreferences"
  add constraint "exploreAsterismPreferences_imageSurvey_fkey"
  foreign key ("imageSurvey")
  references "public"."exploreImageSurvey"
  ("id") on update restrict on delete restrict;

alter table "public"."exploreAsterismPreferences" add column "imageSurveyDefault" text
 null;

alter table "public"."exploreAsterismPreferences"
  add constraint "exploreAsterismPreferences_imageSurveyDefault_fkey"
  foreign key ("imageSurveyDefault")
  references "public"."exploreImageSurvey"
  ("id") on update restrict on delete restrict;
