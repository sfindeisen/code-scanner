from django.contrib import admin
from django.urls import include, path
from rest_framework import routers

from books import views

router = routers.DefaultRouter()
router.register("books", views.BookViewSet)

urlpatterns = [
    path("admin/", admin.site.urls),
    path("api/", include(router.urls)),
    path("", views.BookList.as_view(), name="books"),
    path("orders/", include("orders.urls")),
]
