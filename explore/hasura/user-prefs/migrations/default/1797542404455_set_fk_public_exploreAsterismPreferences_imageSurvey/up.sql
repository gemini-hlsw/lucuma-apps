alter table "public"."exploreAsterismPreferences"
  add constraint "exploreAsterismPreferences_imageSurvey_fkey"
  foreign key ("imageSurvey")
  references "public"."exploreImageSurvey"
  ("id") on update restrict on delete restrict;
