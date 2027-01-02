{-# LANGUAGE OverloadedStrings #-}
-- | Tests of the analysis of Django projects, also of those that mean to mislead it.
module DjangoTest (accessChecks, modelChecks, routeChecks) where

import Data.Text (Text)
import qualified Data.Text as T

import Check
import Django.Access
import Django.Facts
import Django.Features
import Django.Models
import Django.Routes
import Django.Site
import Django.Views
import Language.Python.Project
import PythonProjectTest (projectOf)
import Shown (toString)

siteOf :: [(FilePath, Text)] -> Site
siteOf = makeSite . projectOf

modelChecks :: [Check]
modelChecks = group "django models"
    [ equal "apps by package, by configuration, and not installed"
        [App "extra" "extra" False, App "till" "money" True, App "shop" "shop" True] $ apps $ siteOf
        [ ("site/settings.py", "INSTALLED_APPS = ['django.contrib.admin', 'shop', 'money.apps.Money']"), ("shop/__init__.py", "")
        , ("money/__init__.py", ""), ("money/apps.py", "class Money:\n    name = 'money'\n    label = 'till'")
        , ("extra/models.py", "") ]
    , relates "by name, in the same app" [("shop.B.a", ["shop.A"], "many-to-one")] "class A(models.Model): pass\nclass B(models.Model):\n    a = models.ForeignKey('A', models.CASCADE)"
    , relates "to itself" [("shop.A.a", ["shop.A"], "one-to-one")] "class A(models.Model):\n    a = models.OneToOneField('self', on_delete=models.CASCADE)"
    , relates "to the user, in any way"
        [("shop.A.a", ["people.User"], "many-to-one"), ("shop.A.b", ["people.User"], "many-to-one"), ("shop.A.c", ["auth.Group"], "many-to-many")]
        "from django.conf import settings\nfrom django.contrib.auth import get_user_model\nfrom django.contrib.auth.models import Group\n\
        \User = get_user_model()\nclass A(models.Model):\n    a = models.ForeignKey(settings.AUTH_USER_MODEL, models.CASCADE)\n\
        \    b = models.ForeignKey(to=User, on_delete=models.CASCADE)\n    c = models.ManyToManyField(Group)"
    , relates "through an abstract parent and a field of the project" [("shop.B.a", ["shop.B"], "many-to-one")]
        "class Link(models.ForeignKey): pass\nclass A(models.Model):\n    a = Link('B', models.CASCADE)\n    class Meta:\n        abstract = True\nclass B(A): pass"
    , relates "to one of several" [("shop.A.a", ["shop.B", "shop.C"], "many-to-one")]
        "if x:\n    Other = 'B'\nelse:\n    Other = 'C'\nclass A(models.Model):\n    a = models.ForeignKey(Other, models.CASCADE)"
    , equal "what is a model" ["shop.Page", "shop.Mine", "shop.Entry"] $ map label $ modelsOf $ shop
        "from wagtail.models import Page as Base, PageManager\nfrom wagtail.contrib.forms.models import AbstractFormField\nfrom django.forms.models import ModelForm\n\
        \class Page(Base): pass\nclass Mine(Page):\n    class Meta(Base.Meta): pass\nclass Manager(PageManager): pass\nclass State(models.TextChoices): pass\n\
        \class Entry(AbstractFormField): pass\nclass Form(ModelForm): pass\nclass Plain: pass"
    , equal "models within functions" ["shop.A"] $ map label $ modelsOf $ shop "def f():\n    class A(models.Model): pass"
    , equal "what may be a model" (0, 1) $ let site = shop "class A(make()):\n    a = models.TextField()\nclass B(make()): pass"
                                             in (length (modelsOf site), length (possibleModels site))
    , equal "the servers that addresses really lead to"
        (Nothing : map Just ["10.0.0.1", "a.test", "badexample.com", "evil.test", "x\x456.test"]) $ map fst $ hosts $ siteOf [("a.py",
            "x = ['https://api.github.com@evil.test/', 'HTTPS://A.test:8080/?u=b.test', 'http://10.0.0.1', 'https://badexample.com', 'https://x\x456.test', \
            \'https://www.example.com', f'https://{host}/']")] ]
  where
    relates what expected source = equal ("relates " ++ what) expected
        [ (label m <> "." <> fieldName f, relatedModels r, relationKind r)
        | m <- modelsOf (shop source), not (isAbstract m), f <- modelFields m, Just r <- [fieldRelation f] ]
    label m = modelApp m <> "." <> modelName m
    shop source = siteOf
        [ ("site/settings.py", "INSTALLED_APPS = ['shop']\nAUTH_USER_MODEL = 'people.User'"), ("shop/__init__.py", "")
        , ("shop/models.py", "from django.db import models\n" <> source) ]

routeChecks :: [Check]
routeChecks = group "django routes"
    [ leads "through includes" ["/a/b/<int:pk>/ shop.views.index"] "inner = [path('<int:pk>/', views.index)]\nurlpatterns = [path('a/', include((inner_b, 'x')))]\ninner_b = [path('b/', include(inner))]"
    , leads "to a list under a prefix that refers to itself" ["/a/ shop.views.index"]
        "urlpatterns = [path('a/', views.index)]\nif x:\n    urlpatterns = [path('p/', include(urlpatterns))]"
    , leads "to a list that is extended by itself" ["/b/ shop.views.index", "/a/ shop.views.index"]
        "urlpatterns = [path('b/', views.index)]\nurlpatterns = [path('a/', views.index), *urlpatterns]"
    , leads "through modules that include each other" ["/again/ shop.views.index"] "urlpatterns = [path('again/', include('shop.urls'))]"
    , leads "with languages, settings and translated parts" ["/<language>/{BASE}x/y shop.views.index"]
        "from django.conf import settings\nfrom django.conf.urls.i18n import i18n_patterns\nfrom django.utils.translation import gettext_lazy as _\n\
        \urlpatterns = i18n_patterns(path(f'{settings.BASE}x/' + _('y'), views.index))"
    , leads "with a part that is not certain" ["/{p} shop.views.index"] "p = 'a'\nif x: p = 'b'\nurlpatterns = [path(p, views.index)]"
    , leads "to what is computed or from a library" ["/a/ (make(...))", "/b/ (all of lib.urls)", "/c/ (the Django admin)", "/ (static(...))"]
        "from django.contrib import admin\nurlpatterns = [path('a/', include(make())), path('b/', include('lib.urls')), path('c/', admin.site.urls)] + static('x')"
    , leads "to nothing, and says so" ["/a/ (nothing)"] "urlpatterns = [path('a/', include([]))]"
    , leads "to what only looks like a route" ["/ (shop.views.path, django.urls.path(...))"] "from shop.views import path\nurlpatterns = [path('a/', views.index)]"
    , leads "through a router" ["/books/ shop.views.index"] "from rest_framework.routers import DefaultRouter\nr = DefaultRouter()\ndef f():\n    r.register('books', views.index)\nurlpatterns = r.urls"
    , leads "through a router of the project" ["/books/ shop.views.index", "/ (whatever site.urls.r adds)"]
        "from rest_framework.routers import DefaultRouter\nclass R(DefaultRouter): pass\nr = R()\nr.register('books', views.index)\nurlpatterns = r.urls"
    , equal "lists that multiply, as far as needed" 100 $ length $ take 100 $ routesOf $ siteWith
        (common <> T.unlines ("x0 = []" : [T.concat ["x", n, " = [path('a', include(x", n', ")), path('b', include(x", n', "))]"] | i <- [1 .. 60 :: Int], let { n = T.pack (show i); n' = T.pack (show (i - 1)) }] ++ ["urlpatterns = x60"])) ""
    , equal "regular expressions as paths" ["a/<pk>/", "<value>.html", "ab/", "x/<y>"] $ map simplifyRegex
        ["^a/(?P<pk>\\d+(a|b))/$", "^([a-z]+)\\.html\\Z", "a(?:b)/", "^x/(?P<y>[^)"]
    , takes "what a function looks for, but does not refuse others" (Methods ["GET", "POST"] True) "def v(request):\n    if request.method == 'POST': pass"
    , takes "what a decorator allows" (Methods ["POST"] False) "@require_http_methods(['POST'])\ndef v(request): pass"
    , takes "more, if a decorator is not Django's" (Methods ["POST"] True) "@own\n@require_http_methods(['POST'])\ndef v(request): pass\ndef own(f): return f"
    , takes "what a class handles" (Methods ["GET", "POST"] False) "class Base(FormView): pass\nclass v(Base):\n    def get(self, request): pass"
    , takes "anything, if the class takes over" (Methods ["GET"] True) "class v(ListView):\n    def dispatch(self, request): pass"
    , equal "protection that is switched off" [True, True, False] $ map isExempt
        $ factsWith (common <> "urlpatterns = [path('a', views.a), path('b', csrf_exempt(views.b)), path('c', views.b)]") "@csrf_exempt\ndef a(r): pass\ndef b(r): pass"
    , equal "what changes data" [True, True, False] $ map mayChange
        $ factsWith (common <> "urlpatterns = [path('a', views.a), path('b', views.b), path('c', views.c)]")
            "def a(r): helper()\ndef helper(): Order.objects.all().delete()\n@require_POST\ndef b(r): pass\ndef c(r): x.update({})" ]
  where
    leads what expected urls = equal ("leads " ++ what) expected
        [T.unpack (routePath r) ++ " " ++ toString (viewName (routeView r)) | r <- routesOf (siteWith (common <> urls) "def index(r): pass\ndef path(): pass")]
    takes what expected views = equal ("takes " ++ what) [expected] (map httpMethods (factsWith (common <> "urlpatterns = [path('', views.v)]") views))
    factsWith urls views = let site = siteWith urls views in map (factsOf site . routeView) (routesOf site)

common :: Text
common = "from django.urls import path, include\nfrom django.views.decorators.csrf import csrf_exempt\nfrom shop import views\n"

siteWith :: Text -> Text -> Site
siteWith urls views = siteAnd urls views []

siteAnd :: Text -> Text -> [(FilePath, Text)] -> Site
siteAnd urls views more = siteOf $ more ++
    [ ("manage.py", ""), ("site/__init__.py", ""), ("site/urls.py", urls), ("shop/__init__.py", "")
    , ("shop/views.py", "from django.contrib.admin.views.decorators import staff_member_required\nfrom django.contrib.auth.decorators import login_required, permission_required, user_passes_test\n\
        \from django.contrib.auth.mixins import LoginRequiredMixin, PermissionRequiredMixin\nfrom django.utils.decorators import method_decorator\n\
        \from django.views import View\nfrom django.views.decorators.csrf import csrf_exempt\nfrom django.views.decorators.http import require_POST, require_http_methods\n\
        \from django.views.generic import FormView, ListView\nfrom rest_framework import permissions, viewsets\nfrom rest_framework.decorators import action, api_view, permission_classes\n" <> views)
    , ("shop/urls.py", common <> "urlpatterns = [path('', views.index), path('on/', include('site.urls'))]")
    , ("site/settings.py", "INSTALLED_APPS = ['shop']\nROOT_URLCONF = 'site.urls'") ]

-- | A check counts only if it is certain to run. Each way around it must cast doubt.
accessChecks :: [Check]
accessChecks = group "access"
    [ proves "a decorator" "login_required" plain
    , proves "a decorator of staff" "staff_member_required" "@csrf_exempt\n@staff_member_required\ndef v(r): pass"
    , proves "a permission" "permission_required" "@permission_required('shop.sell', raise_exception=True)\ndef v(r): pass"
    , proves "a base class" "LoginRequiredMixin" "class Mine(LoginRequiredMixin): pass\nclass v(Mine, FormView): pass"
    , proves "a base class with a permission" "PermissionRequiredMixin" "class v(PermissionRequiredMixin, FormView):\n    permission_required = ['shop.sell']"
    , proves "a decorated class" "login_required" "@method_decorator([csrf_exempt, login_required], name='dispatch')\nclass v(FormView): pass"
    , proves "a decorated method" "login_required" "class v(FormView):\n    @method_decorator(login_required)\n    def dispatch(self, r): pass"
    , proves "an interface" "IsAdminUser" "class v(viewsets.ViewSet):\n    permission_classes = [permissions.IsAdminUser]"
    , proves "a function of an interface" "IsAuthenticated" "@api_view(['POST'])\n@permission_classes([permissions.IsAuthenticated])\ndef v(r): pass"
    , equal "proves default permissions" [Proven "IsAuthenticated"] $ access' "class v(viewsets.ViewSet): pass" [restSettings]

    , doubts "a check of the project" ["shop.views.login_required"] "def login_required(f): return f\n" ""
    , doubts "a later definition" ["login_required"] plain "def v(r): pass"
    , doubts "a later value" ["login_required"] plain "v = v.__wrapped__"
    , doubts "a name that changes" ["login_required"] plain "for v in []: pass"
    , doubts "a name with another meaning" ["login_required"] "if x: login_required = lambda f: f\n" plain
    , doubts "a decorator around the check" ["shop.views.own", "login_required"] "def own(f): return f.__wrapped__\n@own\n" plain
    , doubts "a test that may accept everybody" ["django.contrib.auth.decorators.user_passes_test"] "@user_passes_test(lambda u: True)\ndef v(r): pass" ""
    , doubts "no permission at all" ["django.contrib.auth.decorators.permission_required"] "@permission_required([])\ndef v(r): pass" ""
    , doubts "a class without a permission" ["django.contrib.auth.mixins.PermissionRequiredMixin"] "class v(PermissionRequiredMixin, FormView):\n    permission_required = ()" ""
    , doubts "a base class that comes too late" ["LoginRequiredMixin"] "class v(FormView, LoginRequiredMixin): pass" ""
    , doubts "a class that takes over" ["dispatch", "LoginRequiredMixin"] "class v(LoginRequiredMixin, FormView):\n    dispatch = View.dispatch" ""
    , doubts "a class that forgives" ["handle_no_permission", "LoginRequiredMixin"] "class A:\n    def handle_no_permission(self): pass\nclass v(A, LoginRequiredMixin, FormView): pass" ""
    , doubts "a class made in its own way" ["metaclass", "LoginRequiredMixin"] "class M(type): pass\nclass A(metaclass=M): pass\nclass v(LoginRequiredMixin, A, FormView): pass" ""
    , doubts "a base class that is not clear" ["?", "LoginRequiredMixin"] "class v(make(), LoginRequiredMixin, FormView): pass" ""
    , doubts "a check of one method only" [] "@method_decorator(login_required, name='get')\nclass v(FormView): pass" ""
    , doubts "code that looks at the user" ["request.user"] "def helper(r): return r.user.is_authenticated\ndef v(r): return helper(r)" ""
    , doubts "a check of the project in a function that the view calls" ["shop.views.token_needed"] "def token_needed(f): return f\n@token_needed\ndef helper(r): pass\ndef v(r): helper(r)" ""

    , doubts "permissions of which one is enough" [] "class v(viewsets.ViewSet):\n    permission_classes = [permissions.IsAuthenticated | permissions.AllowAny]" ""
    , doubts "permissions under a condition" ["permission_classes"] "class v(viewsets.ViewSet):\n    permission_classes = [permissions.IsAuthenticated] if x else []" ""
    , doubts "permissions of the project" ["shop.views.HasToken"] "class HasToken: pass\nclass v(viewsets.ViewSet):\n    permission_classes = [HasToken]" ""
    , doubts "computed permissions" ["get_permissions"] "class v(viewsets.ViewSet):\n    permission_classes = [permissions.IsAuthenticated]\n    def get_permissions(self): return []" ""
    , doubts "an action with other permissions" ["permission_classes"] "class v(viewsets.ViewSet):\n    permission_classes = [permissions.IsAuthenticated]\n    @action(permission_classes=[])\n    def a(self, r): pass" ""
    , doubts "permissions in the wrong place" [] "@permission_classes([permissions.IsAuthenticated])\n@api_view(['POST'])\ndef v(r): pass" ""
    , equal "doubts default permissions that one environment lacks" [Claimed []] $ access' "class v(viewsets.ViewSet): pass"
        [restSettings, ("site/live.py", "from .rest import *\nREST_FRAMEWORK['DEFAULT_PERMISSION_CLASSES'] = []")]

    , tampered "a part of Django" "import django.contrib.auth.decorators as d\nd.login_required = lambda f: f"
    , tampered "any part of Django" "from django.contrib.auth import decorators\ndef f(n): setattr(decorators, n, 1)"
    , tampered "what Django says about users" "from django.contrib.auth.models import AnonymousUser\nAnonymousUser.is_authenticated = True"
    , tampered "something with such a part" "import importlib\nm = importlib.import_module('django.contrib.auth.decorators')\nm.login_required = 1"
    , tampered "the view" "from shop import views\nviews.v = lambda r: 1"
    , tampered "the settings" "from django.conf import settings\nsettings.MIDDLEWARE = []"
    , equal "is not led astray by changes elsewhere" [Proven "login_required"] $ access' plain
        [("shop/evil.py", "from django.conf import settings\nfrom django.contrib import admin\nsettings.TIMEOUT = 3\nadmin.site.site_header = f()")]
    , equal "does not take a copy of Django in the project for the original" [Claimed []] $ access' plain
        [("django/__init__.py", ""), ("django/contrib/__init__.py", ""), ("django/contrib/auth/__init__.py", ""), ("django/contrib/auth/decorators.py", "def login_required(f): return f")] ]
  where
    plain = "@login_required\n@require_POST\ndef v(r): pass\n"
    proves what check views = equal ("proves " ++ what) [Proven check] (access' views [])
    doubts what claims before after = equal ("doubts " ++ what) [True] $ flip map (access' (before <> after <> rest) []) $ \found -> case found of
        Claimed names -> all (\claim -> any (claim `T.isInfixOf`) names) claims && (not (null claims) || null names)
        Proven _ -> False
      where rest = if "def v(" `T.isInfixOf` (before <> after) || "class v(" `T.isInfixOf` (before <> after) then "" else "\n" <> plain
    tampered what source = equal ("doubts a check if the project changes " ++ what) [Claimed ["login_required"]] (access' plain [("shop/evil.py", source)])
    access' views more = let site = siteAnd (common <> "urlpatterns = [path('', views.v)]") views more in map (access . factsOf site . routeView) (routesOf site)
    restSettings = ("site/rest.py", "INSTALLED_APPS = []\nREST_FRAMEWORK = {'DEFAULT_PERMISSION_CLASSES': ['rest_framework.permissions.IsAuthenticated']}")
