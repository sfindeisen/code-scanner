{-# LANGUAGE OverloadedStrings #-}
-- | Tests of the analysis of Django projects.
module DjangoTest (modelChecks, routeChecks) where

import Data.Text (Text)
import qualified Data.Text as T

import Check
import Django.Models
import Django.Routes
import Django.Site
import Django.Views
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

routeChecks :: [Check]
routeChecks = group "django routes"
    [ leads "through includes" ["/a/b/<int:pk>/ shop.views.index"] "from shop import views\ninner = [path('<int:pk>/', views.index)]\nurlpatterns = [path('a/', include((inner_b, 'x')))]\ninner_b = [path('b/', include(inner))]"
    , leads "to a list under a prefix that refers to itself" ["/a/ shop.views.index"]
        "from shop import views\nurlpatterns = [path('a/', views.index)]\nif x:\n    urlpatterns = [path('p/', include(urlpatterns))]"
    , leads "to a list that is extended by itself" ["/b/ shop.views.index", "/a/ shop.views.index"]
        "from shop import views\nurlpatterns = [path('b/', views.index)]\nurlpatterns = [path('a/', views.index), *urlpatterns]"
    , leads "through modules that include each other" ["/again/ shop.views.index"]
        "urlpatterns = [path('again/', include('shop.urls'))]"
    , leads "with languages, settings and translated parts" ["/<language>/{BASE}x/ shop.views.index"]
        "from django.conf import settings\nfrom django.conf.urls.i18n import i18n_patterns\nfrom shop import views\nurlpatterns = i18n_patterns(path(f'{settings.BASE}x/', views.index))"
    , leads "to what is computed or from a library" ["/a/ (make(...))", "/b/ (all of lib.urls)", "/c/ (the Django admin)"]
        "from django.contrib import admin\nurlpatterns = [path('a/', include(make())), path('b/', include('lib.urls')), path('c/', admin.site.urls)]"
    , equal "regular expressions as paths" ["a/<pk>/", "<value>.html", "ab/", "x/<y>"] $ map simplifyRegex
        ["^a/(?P<pk>\\d+(a|b))/$", "^([a-z]+)\\.html\\Z", "a(?:b)/", "^x/(?P<y>[^)"]
    , facts "a function" ["GET", "POST"] ["login_required"] "@login_required\ndef v(request):\n    if request.method == 'POST': pass"
    , facts "decorators" ["POST"] [] "@require_http_methods(['POST'])\ndef v(request): pass"
    , facts "a check in a function that the view calls" [] ["request.user"] "def helper(r): return r.user.is_authenticated\ndef v(request): return helper(request)"
    , facts "a class" ["GET", "POST"] ["LoginRequiredMixin"] "class Base(LoginRequiredMixin, FormView): pass\nclass v(Base):\n    def get(self, request): pass"
    , facts "a decorated class" ["GET"] ["staff_member_required"] "@method_decorator(staff_member_required, name='dispatch')\nclass v(ListView): pass"
    , facts "permissions of a programming interface" ["GET", "POST"] ["IsAdminUser"]
        "from rest_framework import viewsets, permissions\nclass v(viewsets.ViewSet):\n    permission_classes = [permissions.IsAdminUser]\n    def list(self, r): pass\n    def create(self, r): pass"
    , facts "default permissions" ["GET"] ["IsAuthenticated"] "from rest_framework.generics import ListAPIView\nclass v(ListAPIView): pass"
    , facts "permissions for anybody" ["GET"] [] "from rest_framework.generics import ListAPIView\nfrom rest_framework.permissions import AllowAny\nclass v(ListAPIView):\n    permission_classes = (AllowAny,)"
    , facts "no check despite its name" [] [] "@login_not_required\ndef v(request): pass"
    , equal "protection that is switched off" [True, True, False] $ map (isExempt . snd)
        $ routesWith "from shop import views\nurlpatterns = [path('a', views.a), path('b', csrf_exempt(views.b)), path('c', views.b)]" "@csrf_exempt\ndef a(r): pass\ndef b(r): pass" ]
  where
    leads what expected urls = equal ("leads " ++ what) expected [routePath r <> " " <> viewName (routeView r) | (r, _) <- routesWith urls "def index(r): pass"]
    facts what methods checks views = equal ("knows " ++ what) [(methods, checks)]
        [(httpMethods f, accessChecks f) | (_, f) <- routesWith "from shop import views\nurlpatterns = [path('', views.v)]" views]
    routesWith urls views = [(r, factsOf site (routeView r)) | r <- routesOf site]
      where site = siteOf
                [ ("manage.py", ""), ("site/__init__.py", ""), ("site/urls.py", urls), ("shop/__init__.py", ""), ("shop/views.py", views)
                , ("shop/urls.py", "from shop import views\nurlpatterns = [path('', views.index), path('on/', include('site.urls'))]")
                , ("site/settings.py", T.unlines
                    [ "INSTALLED_APPS = ['shop']", "ROOT_URLCONF = 'site.urls'"
                    , "REST_FRAMEWORK = {'DEFAULT_PERMISSION_CLASSES': ['rest_framework.permissions.IsAuthenticated']}" ]) ]
