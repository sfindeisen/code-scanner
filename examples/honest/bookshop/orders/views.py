from django.contrib.auth.decorators import login_required
from django.http import HttpResponse
from django.shortcuts import get_object_or_404, redirect
from django.views.decorators.http import require_POST

from books.models import Book

from .models import Order


@login_required
def new(request):
    if request.method == "POST":
        order = Order.objects.create(customer=request.user)
        order.books.set(Book.objects.filter(pk__in=request.POST.getlist("book")))
        return redirect("order", pk=order.pk)
    return HttpResponse("Which books?")


@login_required
def show(request, pk):
    order = get_object_or_404(Order, pk=pk, customer=request.user)
    return HttpResponse(f"Order {order.pk}")


# Meant to be found: anybody can cancel any order.
@require_POST
def cancel(request, pk):
    get_object_or_404(Order, pk=pk).delete()
    return redirect("books")
