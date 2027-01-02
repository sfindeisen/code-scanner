{-# LANGUAGE OverloadedStrings #-}
-- | Tests of the analysis of Django projects.
module DjangoTest (modelChecks) where

import Data.Text (Text)

import Check
import Django.Models
import Django.Site
import PythonProjectTest (projectOf)

siteOf :: [(FilePath, Text)] -> Site
siteOf = makeSite . projectOf

modelChecks :: [Check]
modelChecks = group "django models"
    [ equal "apps by package, by configuration, and not installed"
        [App "extra" "extra" False, App "till" "money" True, App "shop" "shop" True] $ apps $ siteOf
        [ ("site/settings.py", "INSTALLED_APPS = ['django.contrib.admin', 'shop', 'money.apps.Money']"), ("shop/__init__.py", "")
        , ("money/__init__.py", ""), ("money/apps.py", "class Money:\n    name = 'money'\n    label = 'till'")
        , ("extra/models.py", "") ]
    , relates "by name, in the same app" [("shop.B.a", "shop.A", "many-to-one")] "class A(models.Model): pass\nclass B(models.Model):\n    a = models.ForeignKey('A', models.CASCADE)"
    , relates "to itself" [("shop.A.a", "shop.A", "one-to-one")] "class A(models.Model):\n    a = models.OneToOneField('self', on_delete=models.CASCADE)"
    , relates "to the user, in any way"
        [("shop.A.a", "people.User", "many-to-one"), ("shop.A.b", "people.User", "many-to-one"), ("shop.A.c", "auth.Group", "many-to-many")]
        "from django.conf import settings\nfrom django.contrib.auth import get_user_model\nfrom django.contrib.auth.models import Group\n\
        \User = get_user_model()\nclass A(models.Model):\n    a = models.ForeignKey(settings.AUTH_USER_MODEL, models.CASCADE)\n\
        \    b = models.ForeignKey(to=User, on_delete=models.CASCADE)\n    c = models.ManyToManyField(Group)"
    , relates "through an abstract parent and a field of the project" [("shop.B.a", "shop.B", "many-to-one")]
        "class Link(models.ForeignKey): pass\nclass A(models.Model):\n    a = Link('B', models.CASCADE)\n    class Meta:\n        abstract = True\nclass B(A): pass"
    , equal "what is a model" ["shop.Page", "shop.Mine", "shop.Entry"] $ map label $ shop
        "from wagtail.models import Page as Base, PageManager\nfrom wagtail.contrib.forms.models import AbstractFormField\nfrom django.forms.models import ModelForm\n\
        \class Page(Base): pass\nclass Mine(Page): pass\nclass Manager(PageManager): pass\nclass State(models.TextChoices): pass\n\
        \class Entry(AbstractFormField): pass\nclass Form(ModelForm): pass\nclass Plain: pass" ]
  where
    relates what expected source = equal ("relates " ++ what) expected
        [(label m <> "." <> fieldName f, relatedModel r, relationKind r) | m <- shop source, not (isAbstract m), f <- modelFields m, Just r <- [fieldRelation f]]
    label m = modelApp m <> "." <> modelName m
    shop source = modelsOf $ siteOf
        [ ("site/settings.py", "INSTALLED_APPS = ['shop']\nAUTH_USER_MODEL = 'people.User'"), ("shop/__init__.py", "")
        , ("shop/models.py", "from django.db import models\n" <> source) ]
