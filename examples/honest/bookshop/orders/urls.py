from django.urls import path

from . import views

urlpatterns = [
    path("new/", views.new, name="new-order"),
    path("<int:pk>/", views.show, name="order"),
    path("<int:pk>/cancel/", views.cancel, name="cancel-order"),
]
