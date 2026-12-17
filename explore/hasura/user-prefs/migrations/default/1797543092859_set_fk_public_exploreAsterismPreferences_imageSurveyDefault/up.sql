alter table "public"."exploreAsterismPreferences"
  add constraint "exploreAsterismPreferences_imageSurveyDefault_fkey"
  foreign key ("imageSurveyDefault")
  references "public"."exploreImageSurvey"
  ("id") on update restrict on delete restrict;
